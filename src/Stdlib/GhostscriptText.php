<?php declare(strict_types=1);

namespace IiifSearch\Stdlib;

use Omeka\Stdlib\Cli;

/**
 * Extract the text layer of a pdf with ghostscript, when poppler is missing.
 *
 * The outputs are the plain text, like pdftotext, and an alto with the box of
 * each word, used for the search with highlight and the tsv indexes.
 *
 * The device "txtwrite" of ghostscript returns the position of the baseline of
 * each character from the top of the page, so the top and the bottom of a word
 * are estimated from the font size.
 */
class GhostscriptText
{
    /**
     * Zoom of the alto created from pdftohtml, whose default zoom is 1.5.
     */
    const ALTO_ZOOM = 1.5;

    /**
     * Part of the font size below the baseline, for the descenders.
     */
    const DESCENDER = 0.25;

    /**
     * @var \Omeka\Stdlib\Cli
     */
    protected $cli;

    public function __construct(Cli $cli)
    {
        $this->cli = $cli;
    }

    public static function isAvailable(Cli $cli): bool
    {
        return (bool) $cli->getCommandPath('gs');
    }

    /**
     * Get the plain text of a pdf, like pdftotext.
     *
     * @return string|false
     */
    public function toText(string $pdfFilepath)
    {
        $text = $this->cli->execute(sprintf(
            'gs -q -dNOPAUSE -dBATCH -dSAFER -sDEVICE=txtwrite -sOutputFile=- %s',
            escapeshellarg($pdfFilepath)
        ));
        return $text === false
            ? false
            // Ghostscript keeps the layout with leading spaces and uses crlf.
            : preg_replace('~^[ \t]+~m', '', strtr($text, ["\r\n" => "\n"]));
    }

    /**
     * Get the alto of one or more pdf, with the box of each word.
     *
     * The unit and the zoom are the ones of the alto created from pdftohtml.
     * The pages of several pdf are numbered globally.
     *
     * @param string|string[] $pdfFilepaths
     * @param array $source Data of the source pdf: file name and file url.
     * @return string|false
     */
    public function toAlto($pdfFilepaths, array $source = [])
    {
        $pages = [];
        foreach ((array) $pdfFilepaths as $pdfFilepath) {
            $pdfPages = $this->extractPages($pdfFilepath);
            if ($pdfPages === null) {
                return false;
            }
            foreach ($pdfPages as $page) {
                $pages[count($pages) + 1] = $page;
            }
        }

        $zoom = self::ALTO_ZOOM;
        $round = fn ($value) => (string) round($value * $zoom);
        $styles = [];
        $layout = '';
        foreach ($pages as $number => $page) {
            $layout .= sprintf(
                '<Page ID="PG_%1$d" PHYSICAL_IMG_NR="%1$d" WIDTH="%2$s" HEIGHT="%3$s"><PrintSpace HPOS="0" VPOS="0" WIDTH="%2$s" HEIGHT="%3$s">',
                $number, $round($page['width']), $round($page['height'])
            );
            if ($page['lines']) {
                $layout .= sprintf(
                    '<TextBlock ID="TB_%d" HPOS="%s" VPOS="%s" WIDTH="%s" HEIGHT="%s">',
                    $number,
                    $round(min(array_column($page['lines'], 'x_min'))),
                    $round(min(array_column($page['lines'], 'y_min'))),
                    $round(max(array_column($page['lines'], 'x_max')) - min(array_column($page['lines'], 'x_min'))),
                    $round(max(array_column($page['lines'], 'y_max')) - min(array_column($page['lines'], 'y_min')))
                );
                foreach ($page['lines'] as $line) {
                    $styleKey = $line['font'] . '|' . $line['size'];
                    $styles[$styleKey] ??= 'TS_' . (count($styles) + 1);
                    $layout .= sprintf(
                        '<TextLine HPOS="%s" VPOS="%s" WIDTH="%s" HEIGHT="%s" STYLEREFS="%s">',
                        $round($line['x_min']), $round($line['y_min']),
                        $round($line['x_max'] - $line['x_min']), $round($line['y_max'] - $line['y_min']),
                        $styles[$styleKey]
                    );
                    foreach ($line['words'] as $index => $word) {
                        if ($index) {
                            $layout .= '<SP/>';
                        }
                        $layout .= sprintf(
                            '<String HPOS="%s" VPOS="%s" WIDTH="%s" HEIGHT="%s" CONTENT="%s"/>',
                            $round($word['x_min']), $round($word['y_min']),
                            $round($word['x_max'] - $word['x_min']), $round($word['y_max'] - $word['y_min']),
                            $this->escape($word['text'])
                        );
                    }
                    $layout .= '</TextLine>';
                }
                $layout .= '</TextBlock>';
            }
            $layout .= '</PrintSpace></Page>' . "\n";
        }

        $sourceInfo = '';
        if (!empty($source['file_name']) || !empty($source['file_url'])) {
            $sourceInfo = '<sourceImageInformation>'
                . (empty($source['file_name']) ? '' : '<fileName>' . $this->escape($source['file_name']) . '</fileName>')
                . (empty($source['file_url']) ? '' : '<fileIdentifier fileIdentifierLocation="' . $this->escape($source['file_url']) . '">' . $this->escape($source['file_url']) . '</fileIdentifier>')
                . '</sourceImageInformation>';
        }
        $stylesXml = '';
        foreach ($styles as $styleKey => $styleId) {
            [$font, $size] = explode('|', $styleKey, 2);
            $stylesXml .= sprintf('<TextStyle ID="%s" FONTFAMILY="%s" FONTSIZE="%s"/>', $styleId, $this->escape($font), round((float) $size, 1));
        }

        return '<?xml version="1.0" encoding="UTF-8"?>' . "\n"
            . '<alto xmlns="http://www.loc.gov/standards/alto/ns-v4#" xmlns:xlink="http://www.w3.org/1999/xlink" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xsi:schemaLocation="http://www.loc.gov/standards/alto/ns-v4# https://www.loc.gov/standards/alto/v4/alto.xsd">' . "\n"
            . '<Description><MeasurementUnit>pixel</MeasurementUnit>' . $sourceInfo
            . '<Processing ID="PR_1"><processingStepDescription>Extraction of the text layer from pdf to alto</processingStepDescription><processingSoftware><softwareName>ghostscript</softwareName></processingSoftware></Processing></Description>' . "\n"
            . ($stylesXml ? '<Styles>' . $stylesXml . '</Styles>' . "\n" : '')
            . '<Layout>' . "\n" . $layout . '</Layout>' . "\n"
            . '</alto>' . "\n";
    }

    /**
     * Get the pages of a pdf, with their size and their lines of words.
     *
     * The coordinates are in points from the top left of the page.
     */
    protected function extractPages(string $pdfFilepath): ?array
    {
        $sizes = $this->pageSizes($pdfFilepath);
        $output = $this->cli->execute(sprintf(
            'gs -q -dNOPAUSE -dBATCH -dSAFER -sDEVICE=txtwrite -dTextFormat=1 -sOutputFile=- %s',
            escapeshellarg($pdfFilepath)
        ));
        if ($output === false || !$sizes) {
            return null;
        }

        $pages = [];
        $number = 0;
        foreach (preg_split('~<page>~', $output, -1, PREG_SPLIT_NO_EMPTY) as $pageOutput) {
            if (strpos($pageOutput, '</page>') === false) {
                continue;
            }
            ++$number;
            $lines = [];
            preg_match_all('~<line>(.*?)</line>~s', $pageOutput, $lineMatches);
            foreach ($lineMatches[1] as $lineOutput) {
                $line = $this->parseLine($lineOutput);
                if ($line) {
                    $lines[] = $line;
                }
            }
            $pages[$number] = [
                'width' => $sizes[$number][0] ?? reset($sizes)[0],
                'height' => $sizes[$number][1] ?? reset($sizes)[1],
                'lines' => $lines,
            ];
        }
        return $pages;
    }

    /**
     * Group the characters of a line into words.
     */
    protected function parseLine(string $lineOutput): ?array
    {
        $words = [];
        $word = null;
        $font = '';
        $size = 0.0;
        preg_match_all('~<span bbox="[^"]*" font="([^"]*)" size="([^"]*)">(.*?)</span>~s', $lineOutput, $spans, PREG_SET_ORDER);
        foreach ($spans as $span) {
            $font = $font ?: html_entity_decode($span[1], ENT_QUOTES | ENT_XML1, 'UTF-8');
            $spanSize = (float) $span[2];
            $size = max($size, $spanSize);
            preg_match_all('~<char bbox="([-\d.]+) ([-\d.]+) ([-\d.]+) ([-\d.]+)" c="(.*?)"/>~s', $span[3], $chars, PREG_SET_ORDER);
            foreach ($chars as $char) {
                $c = html_entity_decode($char[5], ENT_QUOTES | ENT_XML1, 'UTF-8');
                if (trim($c) === '') {
                    $word && $words[] = $word;
                    $word = null;
                    continue;
                }
                $xMin = (float) $char[1];
                $xMax = (float) $char[3];
                $yMin = (float) $char[2] - $spanSize;
                $yMax = (float) $char[2] + $spanSize * self::DESCENDER;
                if ($word === null) {
                    $word = ['text' => '', 'x_min' => $xMin, 'x_max' => $xMax, 'y_min' => $yMin, 'y_max' => $yMax];
                }
                $word['text'] .= $c;
                $word['x_min'] = min($word['x_min'], $xMin);
                $word['x_max'] = max($word['x_max'], $xMax);
                $word['y_min'] = min($word['y_min'], $yMin);
                $word['y_max'] = max($word['y_max'], $yMax);
            }
        }
        $word && $words[] = $word;
        if (!$words) {
            return null;
        }

        return [
            'text' => implode(' ', array_column($words, 'text')),
            'font' => $font,
            'size' => $size,
            'x_min' => min(array_column($words, 'x_min')),
            'x_max' => max(array_column($words, 'x_max')),
            'y_min' => min(array_column($words, 'y_min')),
            'y_max' => max(array_column($words, 'y_max')),
            'words' => $words,
        ];
    }

    /**
     * Get the size of each page in points, from the crop box or the media box.
     */
    protected function pageSizes(string $pdfFilepath): array
    {
        $output = $this->cli->execute(sprintf(
            'gs -q -dNODISPLAY -dSAFER -dBATCH -dNOPAUSE -dPDFINFO -dDumpMediaSizes %s 2>&1 < /dev/null',
            escapeshellarg($pdfFilepath)
        ));
        if (!$output) {
            return [];
        }

        $sizes = [];
        preg_match_all('~^Page (\d+) (.*)$~m', $output, $matches, PREG_SET_ORDER);
        foreach ($matches as $match) {
            if (preg_match('~CropBox: \[([-\d.]+) ([-\d.]+) ([-\d.]+) ([-\d.]+)\]~', $match[2], $box)
                || preg_match('~MediaBox: \[([-\d.]+) ([-\d.]+) ([-\d.]+) ([-\d.]+)\]~', $match[2], $box)
            ) {
                $sizes[(int) $match[1]] = [
                    round((float) $box[3] - (float) $box[1], 3),
                    round((float) $box[4] - (float) $box[2], 3),
                ];
            }
        }
        return $sizes;
    }

    protected function escape(string $string): string
    {
        return htmlspecialchars($string, ENT_XML1 | ENT_QUOTES | ENT_SUBSTITUTE, 'UTF-8');
    }
}
