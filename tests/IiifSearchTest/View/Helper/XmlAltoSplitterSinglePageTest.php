<?php declare(strict_types=1);

namespace IiifSearchTest\View\Helper;

use Omeka\Test\AbstractHttpControllerTestCase;

/**
 * A single alto with a single page is paired like the others (issue #2).
 *
 * @group altosplitter
 */
class XmlAltoSplitterSinglePageTest extends AbstractHttpControllerTestCase
{
    protected ?int $itemId = null;

    protected array $filepaths = [];

    public function tearDown(): void
    {
        foreach ($this->filepaths as $filepath) {
            @unlink($filepath);
        }
        $basePath = $this->basePath();
        foreach (glob("$basePath/iiif-search/{$this->itemId}/*") ?: [] as $filepath) {
            @unlink($filepath);
        }
        @rmdir("$basePath/iiif-search/{$this->itemId}");
        if ($this->itemId) {
            $this->loginAdmin();
            $this->getApplicationServiceLocator()->get('Omeka\ApiManager')->delete('items', $this->itemId);
        }
        parent::tearDown();
    }

    public function testSingleImageGetsItsSinglePageAlto(): void
    {
        $item = $this->prepareItem(1, [1]);
        $splitter = $this->getApplicationServiceLocator()->get('ViewHelperManager')->get('xmlAltoSplitter');

        $path = $splitter($item, 0);

        $this->assertNotNull($path);
        $this->assertStringContainsString('CONTENT="page1"', (string) file_get_contents($path));
        $this->assertNull($splitter($item, 1));
    }

    public function testSinglePageAltoIsPairedByName(): void
    {
        $item = $this->prepareItem(3, [2]);
        $splitter = $this->getApplicationServiceLocator()->get('ViewHelperManager')->get('xmlAltoSplitter');

        $this->assertNull($splitter($item, 0));
        $path = $splitter($item, 1);
        $this->assertNotNull($path);
        $this->assertStringContainsString('CONTENT="page2"', (string) file_get_contents($path));
        $this->assertNull($splitter($item, 2));
    }

    public function testAltoEndpointOfSinglePage(): void
    {
        $item = $this->prepareItem(1, [1]);

        $this->dispatch('/iiif/search/' . $item->id() . '/alto/1.xml');

        $this->assertResponseStatusCode(200);
        $this->assertStringContainsString('CONTENT="page1"', $this->getResponse()->getContent());
    }

    /**
     * @param int $total Number of remote iiif images.
     * @param int[] $altoPages Page numbers of the altos.
     */
    protected function prepareItem(int $total, array $altoPages)
    {
        $this->loginAdmin();
        $services = $this->getApplicationServiceLocator();
        $basePath = $this->basePath();

        $media = [];
        foreach (range(1, $total + count($altoPages)) as $index) {
            $media[] = ['o:ingester' => 'html', 'html' => (string) $index];
        }
        $item = $services->get('Omeka\ApiManager')
            ->create('items', ['o:is_public' => true, 'o:media' => $media])->getContent();
        $this->itemId = (int) $item->id();

        $connection = $services->get('Omeka\Connection');
        foreach (array_values($item->media()) as $index => $medium) {
            if ($index < $total) {
                $url = sprintf('https://example.org/iiif/2/BOOK_0001_%04d.JP2/info.json', $index + 1);
                $connection->executeStatement(
                    'UPDATE `media` SET `ingester` = "iiif", `renderer` = "iiif", `media_type` = NULL, `has_original` = 0, `source` = ?, `data` = ? WHERE `id` = ?',
                    [$url, json_encode(['@id' => substr($url, 0, -10), 'width' => 100, 'height' => 100]), $medium->id()]
                );
                continue;
            }
            $page = $altoPages[$index - $total];
            $storageId = sprintf('test-single-page-%d-%04d', $this->itemId, $page);
            $filepath = "$basePath/original/$storageId.xml";
            file_put_contents($filepath, $this->alto($page));
            $this->filepaths[] = $filepath;
            $connection->executeStatement(
                'UPDATE `media` SET `media_type` = "application/alto+xml", `storage_id` = ?, `extension` = "xml", `source` = ?, `has_original` = 1 WHERE `id` = ?',
                [$storageId, sprintf('BOOK_0001_%04d.xml', $page), $medium->id()]
            );
        }
        $services->get('Omeka\EntityManager')->clear();
        return $services->get('Omeka\ApiManager')->read('items', $this->itemId)->getContent();
    }

    protected function basePath(): string
    {
        return $this->getApplicationServiceLocator()->get('Config')['file_store']['local']['base_path'] ?: OMEKA_PATH . '/files';
    }

    protected function alto(int $page): string
    {
        return <<<XML
            <?xml version="1.0" encoding="UTF-8"?>
            <alto xmlns="http://www.loc.gov/standards/alto/ns-v3#">
              <Layout><Page ID="p$page" WIDTH="100" HEIGHT="100"><PrintSpace><TextBlock><TextLine>
                <String CONTENT="page$page" HPOS="1" VPOS="1" WIDTH="10" HEIGHT="10"/>
              </TextLine></TextBlock></PrintSpace></Page></Layout>
            </alto>
            XML;
    }

    protected function loginAdmin(): void
    {
        $auth = $this->getApplicationServiceLocator()->get('Omeka\AuthenticationService');
        $adapter = $auth->getAdapter();
        $adapter->setIdentity('admin@example.com');
        $adapter->setCredential('root');
        $auth->authenticate();
    }
}
