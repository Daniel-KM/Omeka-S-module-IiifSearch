<?php declare(strict_types=1);

namespace IiifSearchTest\Stdlib;

use IiifSearch\Stdlib\GhostscriptText;
use Laminas\Log\Logger;
use Laminas\Log\Writer\Noop;
use Omeka\Stdlib\Cli;
use PHPUnit\Framework\TestCase;

/**
 * The outputs of ghostscript come from an ocerized pdf of two pages, so the
 * tests run without ghostscript.
 *
 * The fixture "pdftotext-bbox.html" is the output of poppler on the same pdf.
 */
class GhostscriptTextTest extends TestCase
{
    protected function fixture(string $name): string
    {
        return file_get_contents(dirname(__DIR__, 2) . '/fixtures/ghostscript/' . $name);
    }

    protected function ghostscript(): GhostscriptText
    {
        $outputs = [
            '-dPDFINFO' => $this->fixture('gs-pdfinfo.txt'),
            '-dTextFormat=1' => $this->fixture('gs-text-format-1.xml'),
            '-sDEVICE=txtwrite' => $this->fixture('gs-text.txt'),
        ];
        $cli = new class(new Logger(['writers' => [['name' => Noop::class]]]), 'exec', $outputs) extends Cli {
            protected $outputs;

            public function __construct($logger, $executeStrategy, array $outputs)
            {
                parent::__construct($logger, $executeStrategy);
                $this->outputs = $outputs;
            }

            public function execute($command)
            {
                foreach ($this->outputs as $option => $output) {
                    if (strpos($command, $option) !== false) {
                        return $output;
                    }
                }
                return false;
            }
        };
        return new GhostscriptText($cli);
    }

    public function testToTextRemovesTheLayoutSpaces(): void
    {
        $text = $this->ghostscript()->toText('scan.pdf');
        $this->assertStringContainsString("Stèle égyptienne du Musée\n", $text);
        $this->assertStringContainsString("Troisième ligne : papyrus & ostraca\n", $text);
        $this->assertDoesNotMatchRegularExpression('~^ ~m', $text);
    }

    public function testToAltoIsAValidAltoWithAllPages(): void
    {
        $alto = $this->ghostscript()->toAlto('scan.pdf', ['file_name' => 'scan.pdf']);
        $xml = simplexml_load_string($alto);
        $this->assertNotFalse($xml);
        $xml->registerXPathNamespace('a', 'http://www.loc.gov/standards/alto/ns-v4#');

        $pages = $xml->xpath('//a:Page');
        $this->assertCount(2, $pages);
        // Size of the pages in points with the zoom of pdftohtml (1.5).
        $this->assertSame(['504', '151'], [(string) $pages[0]['WIDTH'], (string) $pages[0]['HEIGHT']]);
        $this->assertSame(['504', '79'], [(string) $pages[1]['WIDTH'], (string) $pages[1]['HEIGHT']]);

        $contents = array_map(fn ($s) => (string) $s['CONTENT'], $xml->xpath('//a:String'));
        $this->assertSame(['Stèle', 'égyptienne', 'du', 'Musée'], array_slice($contents, 0, 4));
        $this->assertContains('&', $contents);
        $this->assertSame('Seconde', (string) $xml->xpath('//a:Page[2]//a:String')[0]['CONTENT']);
        $this->assertSame('scan.pdf', (string) $xml->Description->sourceImageInformation->fileName);
    }

    /**
     * The boxes of the words are the ones of pdftotext, with some pixels.
     */
    public function testToAltoBoxesMatchPdftotext(): void
    {
        $xml = simplexml_load_string($this->ghostscript()->toAlto('scan.pdf'));
        $xml->registerXPathNamespace('a', 'http://www.loc.gov/standards/alto/ns-v4#');
        $strings = $xml->xpath('//a:Page[1]//a:String');

        $bbox = simplexml_load_string($this->fixture('pdftotext-bbox.html'));
        $index = 0;
        foreach ($bbox->body->doc->page[0]->word as $word) {
            $string = $strings[$index++];
            $this->assertSame((string) $word, (string) $string['CONTENT']);
            $this->assertEqualsWithDelta((float) $word['xMin'] * 1.5, (float) $string['HPOS'], 2);
            $this->assertEqualsWithDelta(((float) $word['xMax'] - (float) $word['xMin']) * 1.5, (float) $string['WIDTH'], 2);
            $this->assertEqualsWithDelta((float) $word['yMin'] * 1.5, (float) $string['VPOS'], 3);
            $this->assertEqualsWithDelta(((float) $word['yMax'] - (float) $word['yMin']) * 1.5, (float) $string['HEIGHT'], 3);
        }
        $this->assertSame(count($strings), $index);
    }
}
