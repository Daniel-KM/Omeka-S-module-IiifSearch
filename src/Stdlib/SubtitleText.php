<?php declare(strict_types=1);

namespace IiifSearch\Stdlib;

/**
 * Extract the text of the cues of a WebVTT or SubRip file.
 *
 * Copy:
 * @see \BulkImport\Stdlib\SubtitleText
 */
final class SubtitleText
{
    public const MEDIA_TYPES = [
        'text/vtt',
        'application/x-subrip',
    ];

    /**
     * Get the text of the cues, one line by cue, without timings nor tags.
     */
    public static function fromString(string $content): string
    {
        $content = self::toUtf8($content);
        $content = trim(strtr($content, ["\r\n" => "\n", "\r" => "\n"]));
        $cues = [];
        foreach (preg_split('~\n\s*\n~', $content) as $block) {
            $lines = explode("\n", trim($block));
            // Header and metadata blocks of WebVTT.
            if (preg_match('~^(?:WEBVTT|NOTE|STYLE|REGION)\b~', $lines[0])) {
                continue;
            }
            $texts = [];
            $hasTiming = false;
            foreach ($lines as $line) {
                if (strpos($line, '-->') !== false) {
                    $hasTiming = true;
                    continue;
                }
                // The cue identifier or number is before the timing.
                if (!$hasTiming) {
                    continue;
                }
                // Html-like tags (<i>, <v Name>, <00:00:01.000>) and ass tags
                // ({\an8}).
                $line = preg_replace(['~</?[a-z][^>]*>|<\d[\d:.]*>~i', '~\{\\\\[^}]*\}~'], '', $line);
                $line = trim(html_entity_decode($line, ENT_QUOTES | ENT_HTML5, 'UTF-8'));
                if ($line !== '') {
                    $texts[] = $line;
                }
            }
            if ($texts) {
                $cues[] = implode(' ', $texts);
            }
        }
        return implode("\n", $cues);
    }

    /**
     * Convert the content to utf-8 without byte order mark. The old SubRip files
     * have often another encoding, that is not declared.
     */
    private static function toUtf8(string $content): string
    {
        foreach (["\xEF\xBB\xBF" => 'UTF-8', "\xFF\xFE" => 'UTF-16LE', "\xFE\xFF" => 'UTF-16BE'] as $bom => $encoding) {
            if (strncmp($content, $bom, strlen($bom)) === 0) {
                return mb_convert_encoding(substr($content, strlen($bom)), 'UTF-8', $encoding);
            }
        }
        return mb_check_encoding($content, 'UTF-8')
            ? $content
            : mb_convert_encoding($content, 'UTF-8', 'Windows-1252');
    }

    public static function fromFile(string $filepath): string
    {
        $content = is_readable($filepath) ? file_get_contents($filepath) : false;
        return $content === false ? '' : self::fromString($content);
    }
}
