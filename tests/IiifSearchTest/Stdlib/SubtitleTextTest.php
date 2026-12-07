<?php declare(strict_types=1);

namespace IiifSearchTest\Stdlib;

use IiifSearch\Stdlib\SubtitleText;
use PHPUnit\Framework\TestCase;

class SubtitleTextTest extends TestCase
{
    public function testWebVtt(): void
    {
        $vtt = "\xEF\xBB\xBFWEBVTT\nKind: captions\nLanguage: fr\n\n"
            . "NOTE A comment\non two lines\n\n"
            . "STYLE\n::cue { color: red }\n\n"
            . "1\n00:00:01.000 --> 00:00:02.000 align:start\n<v Jean>Bonjour <i>à</i> tous &amp; bienvenue\n\n"
            . "cue-2\n00:00:03.000 --> 00:00:04.000\n<00:00:03.500>Deuxième\nligne\n";
        $this->assertSame("Bonjour à tous & bienvenue\nDeuxième ligne", SubtitleText::fromString($vtt));
    }

    public function testSubRip(): void
    {
        $srt = "1\r\n00:00:01,000 --> 00:00:02,000\r\n{\\an8}Hello\r\n\r\n"
            . "2\r\n00:00:03,000 --> 00:00:04,000\r\n<i>World</i>\r\n\r\n"
            . "3\r\n00:00:05,000 --> 00:00:06,000\r\n\r\n";
        $this->assertSame("Hello\nWorld", SubtitleText::fromString($srt));
    }

    /**
     * The encoding of the old SubRip files is not declared.
     *
     * @dataProvider encodingProvider
     */
    public function testEncoding(string $bom, string $encoding): void
    {
        $srt = "1\n00:00:01,000 --> 00:00:02,000\nÉté français\n";
        $this->assertSame('Été français', SubtitleText::fromString($bom . mb_convert_encoding($srt, $encoding, 'UTF-8')));
    }

    public function encodingProvider(): array
    {
        return [
            'utf-8' => ['', 'UTF-8'],
            'windows-1252' => ['', 'Windows-1252'],
            'utf-16 little endian' => ["\xFF\xFE", 'UTF-16LE'],
            'utf-16 big endian' => ["\xFE\xFF", 'UTF-16BE'],
        ];
    }

    public function testBlankLineWithSpacesSeparatesCues(): void
    {
        $srt = "1\n00:00:01,000 --> 00:00:02,000\nUn\n \n2\n00:00:03,000 --> 00:00:04,000\nDeux\n";
        $this->assertSame("Un\nDeux", SubtitleText::fromString($srt));
    }

    public function testComparisonSignsAreNotTags(): void
    {
        $srt = "1\n00:00:01,000 --> 00:00:02,000\n5 < 6 et <b>7</b> > 3\n";
        $this->assertSame('5 < 6 et 7 > 3', SubtitleText::fromString($srt));
    }

    public function testEmptyOrInvalid(): void
    {
        $this->assertSame('', SubtitleText::fromString(''));
        $this->assertSame('', SubtitleText::fromString("WEBVTT\n\nNOTE only a note\n"));
        $this->assertSame('', SubtitleText::fromFile('/nonexistent/file.vtt'));
    }
}
