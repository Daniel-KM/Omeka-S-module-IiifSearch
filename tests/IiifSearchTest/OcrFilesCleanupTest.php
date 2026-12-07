<?php declare(strict_types=1);

namespace IiifSearchTest;

use CommonTest\AbstractHttpControllerTestCase;
use IiifSearch\Job\CleanupOcrFiles;
use IiifSearch\Stdlib\OcrFiles;

/**
 * The files of the module are removed with the item, and the cleanup job
 * removes the ones of the items deleted before.
 */
class OcrFilesCleanupTest extends AbstractHttpControllerTestCase
{
    protected $basePath;

    protected $previousInclude;

    public function setUp(): void
    {
        parent::setUp();
        $this->loginAsAdmin();
        $config = $this->getApplicationServiceLocator()->get('Config');
        $this->basePath = $config['file_store']['local']['base_path'] ?: (OMEKA_PATH . '/files');
        $settings = $this->getApplicationServiceLocator()->get('Omeka\Settings');
        $this->previousInclude = $settings->get('iiifsearch_extract_query_include');
        $settings->set('iiifsearch_extract_query_include', '');
    }

    public function tearDown(): void
    {
        $this->loginAsAdmin();
        $this->getApplicationServiceLocator()->get('Omeka\Settings')
            ->set('iiifsearch_extract_query_include', $this->previousInclude);
        parent::tearDown();
    }

    protected function createFiles(int $itemId): array
    {
        $paths = [
            "$this->basePath/iiif-search/$itemId.by-word.tsv",
            "$this->basePath/iiif-search/$itemId.toc.json",
            "$this->basePath/iiif-search/$itemId/pairing.json",
            "$this->basePath/iiif-search/$itemId/.htaccess",
            "$this->basePath/alto/$itemId-page-001.alto.xml",
        ];
        foreach ($paths as $path) {
            @mkdir(dirname($path), 0775, true);
            file_put_contents($path, 'x');
        }
        return $paths;
    }

    public function testPathsDoNotMatchAnotherItem(): void
    {
        $itemId = 999000001;
        $this->createFiles($itemId);
        $other = "$this->basePath/alto/{$itemId}0-page-001.alto.xml";
        file_put_contents($other, 'x');
        try {
            $this->assertCount(4, OcrFiles::paths($this->basePath, $itemId));
            $this->assertSame(6, OcrFiles::remove($this->basePath, $itemId));
            $this->assertSame([], OcrFiles::paths($this->basePath, $itemId));
            $this->assertFileExists($other);
        } finally {
            @unlink($other);
        }
    }

    public function testFilesRemovedWithItem(): void
    {
        $api = $this->getApplicationServiceLocator()->get('Omeka\ApiManager');
        $itemId = (int) $api->create('items', [])->getContent()->id();
        $paths = $this->createFiles($itemId);

        $api->delete('items', $itemId);

        foreach ($paths as $path) {
            $this->assertFileDoesNotExist($path);
        }
        $this->assertDirectoryDoesNotExist("$this->basePath/iiif-search/$itemId");
    }

    public function testCleanupRemovesFilesOfDeletedItemsWithoutPolicy(): void
    {
        $api = $this->getApplicationServiceLocator()->get('Omeka\ApiManager');
        $keptId = (int) $api->create('items', [])->getContent()->id();
        $deletedId = 999000002;
        $keptPaths = $this->createFiles($keptId);
        $deletedPaths = $this->createFiles($deletedId);
        try {
            $this->runCleanup();
            foreach ($deletedPaths as $path) {
                $this->assertFileDoesNotExist($path);
            }
            foreach ($keptPaths as $path) {
                $this->assertFileExists($path);
            }
        } finally {
            OcrFiles::remove($this->basePath, $keptId);
            OcrFiles::remove($this->basePath, $deletedId);
            $api->delete('items', $keptId);
        }
    }

    protected function runCleanup(): void
    {
        $services = $this->getApplicationServiceLocator();
        $entityManager = $services->get('Omeka\EntityManager');
        $job = new \Omeka\Entity\Job();
        $job->setStatus(\Omeka\Entity\Job::STATUS_IN_PROGRESS);
        $job->setClass(CleanupOcrFiles::class);
        $job->setArgs([]);
        $entityManager->persist($job);
        $entityManager->flush();
        $jobId = $job->getId();
        try {
            (new CleanupOcrFiles($job, $services))->perform();
        } finally {
            $services->get('Omeka\Connection')->executeStatement('DELETE FROM `job` WHERE `id` = ?', [$jobId]);
        }
    }
}
