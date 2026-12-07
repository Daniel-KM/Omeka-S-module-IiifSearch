<?php declare(strict_types=1);

namespace IiifSearchTest\Stdlib;

use DOMDocument;
use DOMXPath;
use IiifSearch\Stdlib\ToAltoConverter;
use IiifSearch\Stdlib\XmlMediaClassifier;
use PHPUnit\Framework\TestCase;

/**
 * A source without words (hocr or tei with lines only, from eScriptorium or
 * kraken) is converted into an alto with one String by word.
 */
class ToAltoConverterLinesTest extends TestCase
{
    protected $source;

    protected $target;

    protected function setUp(): void
    {
        $this->source = tempnam(sys_get_temp_dir(), 'iiifsearch');
        $this->target = tempnam(sys_get_temp_dir(), 'iiifsearch') . '.alto.xml';
    }

    protected function tearDown(): void
    {
        @unlink($this->source);
        @unlink($this->target);
    }

    protected function convert(string $content, string $classification): array
    {
        file_put_contents($this->source, $content);
        $this->assertTrue((new ToAltoConverter())->convert($this->source, $classification, $this->target));
        $dom = new DOMDocument();
        $this->assertTrue($dom->load($this->target));
        $xpath = new DOMXPath($dom);
        $xpath->registerNamespace('alto', 'http://www.loc.gov/standards/alto/ns-v4#');
        $strings = [];
        foreach ($xpath->query('//alto:TextLine/alto:String') as $node) {
            $strings[] = [
                $node->getAttribute('CONTENT'),
                (int) $node->getAttribute('HPOS'),
                (int) $node->getAttribute('WIDTH'),
            ];
        }
        return $strings;
    }

    public function testHocrLinesWithoutWords(): void
    {
        $hocr = <<<'HTML'
            <html xmlns="http://www.w3.org/1999/xhtml"><head><meta name="ocr-system" content="kraken"/></head><body>
            <div class="ocr_page" title="bbox 0 0 1000 2000; image page.png">
              <span class="ocr_line" title="bbox 100 20 300 60">112760) Dian  Bordco</span>
            </div>
            </body></html>
            HTML;
        $this->assertSame([
            ['112760)', 100, 74],
            ['Dian', 184, 42],
            ['Bordco', 236, 63],
        ], $this->convert($hocr, XmlMediaClassifier::TYPE_HOCR));
    }

    public function testTeiZoneLines(): void
    {
        $tei = <<<'XML'
            <TEI xmlns="http://www.tei-c.org/ns/1.0"><teiHeader/>
              <facsimile>
                <surface xml:id="s1" ulx="0" uly="0" lrx="1000" lry="2000" source="page.png">
                  <zone xml:id="b1" ulx="100" uly="20" lrx="300" lry="100">
                    <zone xml:id="l1" ulx="100" uly="20" lrx="300" lry="60"><line>112760) Dian Bordco</line></zone>
                  </zone>
                </surface>
              </facsimile>
            </TEI>
            XML;
        $this->assertSame([
            ['112760)', 100, 74],
            ['Dian', 184, 42],
            ['Bordco', 236, 63],
        ], $this->convert($tei, XmlMediaClassifier::TYPE_TEI));
    }
}
