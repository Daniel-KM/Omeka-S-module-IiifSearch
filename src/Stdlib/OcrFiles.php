<?php declare(strict_types=1);

namespace IiifSearch\Stdlib;

/**
 * List and remove the files created by the module for an item.
 *
 * The files under files/original/ are user uploads and are never touched.
 */
final class OcrFiles
{
    /**
     * @return string[] Existing files and directories of the item.
     */
    public static function paths(string $basePath, int $itemId): array
    {
        if ($itemId <= 0) {
            return [];
        }
        $paths = [
            "$basePath/iiif-search/$itemId.full.tsv",
            "$basePath/iiif-search/$itemId.by-word.tsv",
            "$basePath/iiif-search/$itemId.toc.json",
            "$basePath/iiif-search/$itemId",
            "$basePath/alto/$itemId.alto.xml",
            "$basePath/pdf2xml/$itemId.pdf2xml.xml",
            "$basePath/hocr/$itemId.hocr.html",
        ];
        $paths = array_merge($paths, glob("$basePath/alto/$itemId-*.alto.xml") ?: []);
        return array_values(array_filter($paths, 'file_exists'));
    }

    /**
     * @return int Number of removed files and directories.
     */
    public static function remove(string $basePath, int $itemId): int
    {
        $count = 0;
        foreach (self::paths($basePath, $itemId) as $path) {
            if (is_dir($path)) {
                foreach (array_merge(glob("$path/*") ?: [], glob("$path/.[!.]*") ?: []) as $file) {
                    if (is_file($file) && @unlink($file)) {
                        ++$count;
                    }
                }
                if (@rmdir($path)) {
                    ++$count;
                }
            } elseif (@unlink($path)) {
                ++$count;
            }
        }
        return $count;
    }
}
