<?php declare(strict_types=1);

namespace IiifSearch\Stdlib;

/**
 * Split an alto String that contains a whole line into its words.
 *
 * Some tools, like eScriptorium, export one String by line, without word
 * segmentation. The box of each word is estimated in proportion to its
 * characters, the spaces included.
 */
final class AltoStringWords
{
    /**
     * @return array[] List of [word, x, y, width, height], in the order.
     */
    public static function split(string $content, float $x, float $y, float $width, float $height): array
    {
        $content = trim($content);
        if ($content === '' || !preg_match('~\s~u', $content)) {
            return $content === '' ? [] : [[$content, $x, $y, $width, $height]];
        }
        $total = mb_strlen($content);
        $charWidth = $total ? $width / $total : 0;
        $result = [];
        preg_match_all('~\S+~u', $content, $matches, PREG_OFFSET_CAPTURE);
        foreach ($matches[0] as [$word, $byteOffset]) {
            $offset = mb_strlen(substr($content, 0, $byteOffset));
            $result[] = [
                $word,
                $x + $offset * $charWidth,
                $y,
                mb_strlen($word) * $charWidth,
                $height,
            ];
        }
        return $result;
    }
}
