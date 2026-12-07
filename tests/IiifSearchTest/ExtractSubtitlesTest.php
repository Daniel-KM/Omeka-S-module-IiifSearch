<?php declare(strict_types=1);

namespace IiifSearchTest;

use CommonTest\AbstractHttpControllerTestCase;
use IiifSearch\Job\ExtractSubtitles;
use IiifSearch\View\Helper\IiifSearchSubtitleText;
use Laminas\EventManager\Event;
use Omeka\Api\Response;

/**
 * The text of the subtitles is stored in the property of the raw text, except
 * when the module Bulk Import extracts it.
 */
class ExtractSubtitlesTest extends AbstractHttpControllerTestCase
{
    protected const VTT = "WEBVTT\n\n1\n00:00:01.000 --> 00:00:02.000\nBonjour <i>à</i> tous\n";

    protected $itemId;

    protected $mediaId;

    protected $filepath;

    protected $previousSettings = [];

    public function setUp(): void
    {
        parent::setUp();
        $this->loginAsAdmin();
        $services = $this->getApplicationServiceLocator();
        $settings = $services->get('Omeka\Settings');
        foreach ([
            'iiifsearch_extract_content_store' => ['item', 'pdf'],
            'iiifsearch_extract_content_property' => 'bibo:content',
            'iiifsearch_extract_content_language' => '',
            'iiifsearch_extract_content_visibility' => 'public',
        ] as $name => $value) {
            $this->previousSettings[$name] = $settings->get($name);
            $settings->set($name, $value);
        }

        $this->itemId = (int) $services->get('Omeka\ApiManager')->create('items', [])->getContent()->id();
        $storageId = 'iiifsearch_test_' . bin2hex(random_bytes(8));
        $connection = $services->get('Omeka\Connection');
        $now = (new \DateTime())->format('Y-m-d H:i:s');
        $connection->executeStatement(
            'INSERT INTO `resource` (`resource_type`, `is_public`, `created`, `modified`) VALUES (?, 1, ?, ?)',
            [\Omeka\Entity\Media::class, $now, $now]
        );
        $this->mediaId = (int) $connection->lastInsertId();
        $connection->executeStatement(
            'INSERT INTO `media` (`id`, `item_id`, `ingester`, `renderer`, `media_type`, `storage_id`, `extension`, `position`, `has_original`, `has_thumbnails`, `source`)'
            . ' VALUES (?, ?, "upload", "file", "text/vtt", ?, "vtt", 1, 1, 0, "film_fr.vtt")',
            [$this->mediaId, $this->itemId, $storageId]
        );
        $config = $services->get('Config');
        $basePath = $config['file_store']['local']['base_path'] ?: (OMEKA_PATH . '/files');
        $this->filepath = $basePath . '/original/' . $storageId . '.vtt';
        file_put_contents($this->filepath, self::VTT);
        $services->get('Omeka\EntityManager')->clear();
        $this->pendingDispatches(true);
    }

    public function tearDown(): void
    {
        $this->pendingDispatches(true);
        $this->loginAsAdmin();
        @unlink($this->filepath);
        $services = $this->getApplicationServiceLocator();
        foreach ($this->previousSettings as $name => $value) {
            $services->get('Omeka\Settings')->set($name, $value);
        }
        $services->get('Omeka\ApiManager')->delete('items', $this->itemId);
        parent::tearDown();
    }

    public function testJobStoresTextInMediaAndItemOnce(): void
    {
        $this->runJob();
        $this->runJob();

        $api = $this->getApplicationServiceLocator()->get('Omeka\ApiManager');
        foreach ([['media', $this->mediaId], ['items', $this->itemId]] as [$name, $id]) {
            $values = $api->read($name, $id)->getContent()->value('bibo:content', ['all' => true]);
            $this->assertCount(1, $values, $name);
            $this->assertSame('Bonjour à tous', $values[0]->value());
            $this->assertSame('fr', $values[0]->lang());
        }
    }

    public function testMediaCreationDispatchesOnlyWhenMissing(): void
    {
        $this->triggerMediaCreate();
        $this->assertSame([ExtractSubtitles::class], $this->pendingDispatches(true));

        $this->runJob();
        $this->triggerMediaCreate();
        $this->assertSame([], $this->pendingDispatches(true));
    }

    /**
     * Bulk Import stores the text in the subtitle file, so only the item is
     * filled.
     */
    public function testOnlyItemWhenBulkImportExtractsSubtitles(): void
    {
        $services = $this->getApplicationServiceLocator();
        $helper = $services->get('ViewHelperManager')->get('iiifSearchSubtitleText');
        $config = $services->get('Config');
        $basePath = $config['file_store']['local']['base_path'] ?: (OMEKA_PATH . '/files');
        $mappingPaths = new class {
            public function resolve(string $reference): ?string
            {
                return $reference === 'module:file/file.text_vtt.jsdot.ini' ? '/mapping/file.text_vtt.jsdot.ini' : null;
            }
        };
        $bulkHelper = new IiifSearchSubtitleText($helper->target(), $basePath, $mappingPaths);

        $this->assertTrue($bulkHelper->isExtractedByBulkImport('text/vtt'));
        $this->assertFalse($bulkHelper->isExtractedByBulkImport('application/x-subrip'));
        $this->assertFalse($bulkHelper->isMediaTarget('text/vtt'));
        $this->assertTrue($bulkHelper->isMediaTarget('application/x-subrip'));

        $item = $services->get('Omeka\EntityManager')->find(\Omeka\Entity\Item::class, $this->itemId);
        $itemRepresentation = $services->get('Omeka\ApiManager')->read('items', $this->itemId)->getContent();
        $this->assertTrue($bulkHelper->isMissing($item));
        $this->assertCount(1, $bulkHelper->medias($itemRepresentation));

        // Without the target item, there is nothing to do.
        $mediaOnly = ['item' => false] + $helper->target();
        $bulkMediaOnlyHelper = new IiifSearchSubtitleText($mediaOnly, $basePath, $mappingPaths);
        $this->assertFalse($bulkMediaOnlyHelper->isMissing($item));
        $this->assertSame([], $bulkMediaOnlyHelper->medias($itemRepresentation));
    }

    public function testNoTargetWithoutStore(): void
    {
        $services = $this->getApplicationServiceLocator();
        $services->get('Omeka\Settings')->set('iiifsearch_extract_content_store', ['extracted']);
        $factory = new \IiifSearch\Service\ViewHelper\IiifSearchSubtitleTextFactory();
        $helper = $factory($services, 'iiifSearchSubtitleText');
        $this->assertNull($helper->target());
        $item = $services->get('Omeka\EntityManager')->find(\Omeka\Entity\Item::class, $this->itemId);
        $this->assertFalse($helper->isMissing($item));
    }

    protected function runJob(): void
    {
        $services = $this->getApplicationServiceLocator();
        $jobEntity = new \Omeka\Entity\Job();
        $jobEntity->setStatus(\Omeka\Entity\Job::STATUS_IN_PROGRESS);
        $jobEntity->setClass(ExtractSubtitles::class);
        $jobEntity->setArgs(['item_ids' => (string) $this->itemId]);
        $entityManager = $services->get('Omeka\EntityManager');
        $entityManager->persist($jobEntity);
        $entityManager->flush();
        $jobId = $jobEntity->getId();
        try {
            (new ExtractSubtitles($jobEntity, $services))->perform();
        } finally {
            $entityManager->clear();
            $services->get('Omeka\Connection')->executeStatement('DELETE FROM `job` WHERE `id` = ?', [$jobId]);
        }
    }

    protected function triggerMediaCreate(): void
    {
        $services = $this->getApplicationServiceLocator();
        $media = $services->get('Omeka\EntityManager')->find(\Omeka\Entity\Media::class, $this->mediaId);
        $module = $services->get('ModuleManager')->getModule('IiifSearch');
        $module->setServiceLocator($services);
        $module->extractOcrOfMedia(new Event('api.create.post', null, ['response' => new Response($media)]));
    }

    protected function pendingDispatches(bool $reset = false): array
    {
        $deferred = $this->getApplicationServiceLocator()->get('Common\DeferredJobDispatch');
        $property = new \ReflectionProperty($deferred, 'pending');
        $property->setAccessible(true);
        $classes = array_values(array_filter(
            array_column($property->getValue($deferred), 'class'),
            fn ($class) => strpos($class, 'IiifSearch\\') === 0
        ));
        if ($reset) {
            $property->setValue($deferred, []);
        }
        return $classes;
    }
}
