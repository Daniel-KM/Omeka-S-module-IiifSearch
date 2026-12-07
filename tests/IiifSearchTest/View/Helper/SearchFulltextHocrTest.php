<?php declare(strict_types=1);

namespace IiifSearchTest\View\Helper;

use IiifSearchTest\IiifSearchTestTrait;
use PHPUnit\Framework\TestCase;
use ReflectionProperty;

/**
 * Tests the hits of searchFullTextHocr() via reflection.
 *
 * Uses sample.hocr.html with 2 pages:
 * - Page 1: "The quick brown fox jumps over the lazy dog"
 * - Page 2: "Second page content fox"
 */
class SearchFulltextHocrTest extends TestCase
{
    use IiifSearchTestTrait;

    protected function setProperty(object $helper, string $name, $value): void
    {
        $ref = new ReflectionProperty(get_class($helper), $name);
        $ref->setAccessible(true);
        $ref->setValue($helper, $value);
    }

    protected function buildHocrHelper(array $queryWords): object
    {
        $helper = $this->createHelperStub();

        $item = $this->createMock(\Omeka\Api\Representation\ItemRepresentation::class);
        $item->method('id')->willReturn(42);
        $this->setProperty($helper, 'item', $item);

        $this->setProperty($helper, 'imageSizes', [
            0 => ['id' => 101, 'width' => 2480, 'height' => 3508],
            1 => ['id' => 102, 'width' => 2480, 'height' => 3508],
        ]);
        $this->setProperty($helper, 'queryWords', $queryWords);
        $this->setProperty($helper, 'indexFilePath', $this->getFixturePath('sample.hocr.html'));
        $this->setProperty($helper, 'baseResultUrl', 'http://example.com/iiif/42/annotation/search-result/');
        $this->setProperty($helper, 'baseCanvasUrl', 'http://example.com/iiif/42/canvas/p');

        $logger = $this->createMock(\Laminas\Log\Logger::class);
        $this->setProperty($helper, 'logger', $logger);

        return $helper;
    }

    public function testHocrSearchHitsHaveContext(): void
    {
        $helper = $this->buildHocrHelper(['fox']);
        $result = $this->callProtected($helper, 'searchFullTextHocr', []);
        $this->assertSame(2, $result['hit']);
        $this->assertSame([
            'hits' => [1],
            'match' => 'fox',
            'before' => 'The quick brown ',
            'after' => ' jumps over the lazy dog',
        ], $result['hits'][0]);
        $this->assertSame([
            'hits' => [2],
            'match' => 'fox',
            'before' => 'Second page content ',
            'after' => null,
        ], $result['hits'][1]);
    }

    /**
     * A hocr without words (eScriptorium, kraken) is searched by its lines,
     * split into words.
     */
    public function testHocrLinesWithoutWords(): void
    {
        $filepath = tempnam(sys_get_temp_dir(), 'iiifsearch');
        file_put_contents($filepath, <<<'HTML'
            <html xmlns="http://www.w3.org/1999/xhtml"><body>
            <div class="ocr_page" title="bbox 0 0 2480 3508; ppageno 0">
              <span class="ocr_line" title="bbox 100 20 300 60">112760) Dian  Bordco</span>
            </div>
            </body></html>
            HTML);
        try {
            $helper = $this->buildHocrHelper(['bordco']);
            $this->setProperty($helper, 'indexFilePath', $filepath);
            $result = $this->callProtected($helper, 'searchFullTextHocr', []);
        } finally {
            @unlink($filepath);
        }
        $this->assertSame(1, $result['hit']);
        $zone = $result['resources'][0]['zone'];
        $this->assertSame('Bordco', $zone['text']);
        $this->assertSame(['237', '20', '63', '40'], [$zone['left'], $zone['top'], $zone['width'], $zone['height']]);
        $this->assertSame('112760) Dian ', $result['hits'][0]['before']);
    }
}
