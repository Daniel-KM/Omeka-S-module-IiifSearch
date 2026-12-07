<?php declare(strict_types=1);

namespace IiifSearch\View\Helper;

use IiifSearch\Stdlib\SubtitleText;
use Laminas\View\Helper\AbstractHelper;
use Omeka\Api\Representation\ItemRepresentation;
use Omeka\Api\Representation\MediaRepresentation;

/**
 * Get the text of the subtitles of an item to store in the raw text property.
 *
 * When the module Bulk Import extracts the subtitles via its extraction of
 * metadata, it stores the text in the media, so only the item is filled here.
 */
class IiifSearchSubtitleText extends AbstractHelper
{
    /**
     * @var array|null
     */
    protected $target;

    /**
     * @var string
     */
    protected $basePath;

    /**
     * @var \Mapper\Stdlib\MappingPaths|null Set when Bulk Import extracts the
     * metadata of the medias.
     */
    protected $bulkImportMappingPaths;

    /**
     * @param array|null $target Keys "term", "property_id", "language",
     *   "visibility", "item" and "media" (bool).
     */
    public function __construct(?array $target, string $basePath, $bulkImportMappingPaths = null)
    {
        $this->target = $target;
        $this->basePath = $basePath;
        $this->bulkImportMappingPaths = $bulkImportMappingPaths;
    }

    public function __invoke(): self
    {
        return $this;
    }

    public function target(): ?array
    {
        return $this->target;
    }

    /**
     * @return MediaRepresentation[]
     */
    public function medias(ItemRepresentation $item): array
    {
        $result = [];
        foreach ($item->media() as $media) {
            if ($this->isManaged((string) $media->mediaType(), (bool) $media->hasOriginal())) {
                $result[] = $media;
            }
        }
        return $result;
    }

    public function text(MediaRepresentation $media): string
    {
        return SubtitleText::fromFile($this->basePath . '/original/' . $media->filename());
    }

    /**
     * Get the language from the metadata, else from the filename, like
     * "video_fr.vtt", else the language of the raw text.
     */
    public function language(MediaRepresentation $media): ?string
    {
        $language = (string) $media->value('dcterms:language');
        if ($language !== '') {
            return $language;
        }
        return preg_match('~[._-]([a-z]{2,3}(?:-[a-z0-9]{2,8})?)\.(?:vtt|srt)$~i', (string) $media->source(), $matches)
            ? $matches[1]
            : (($this->target['language'] ?? null) ?: null);
    }

    /**
     * Check if the text of a subtitle of an item is not stored yet.
     */
    public function isMissing(\Omeka\Entity\Item $item): bool
    {
        if (!$this->target) {
            return false;
        }
        foreach ($item->getMedia() as $media) {
            if (!$this->isManaged((string) $media->getMediaType(), (bool) $media->hasOriginal())) {
                continue;
            }
            $text = SubtitleText::fromFile($this->basePath . '/original/' . $media->getFilename());
            if ($text === '') {
                continue;
            }
            if (($this->isMediaTarget((string) $media->getMediaType()) && !$this->hasValue($media, $text))
                || ($this->target['item'] && !$this->hasValue($item, $text))
            ) {
                return true;
            }
        }
        return false;
    }

    /**
     * Check if the text is stored in the subtitle file, unless Bulk Import does.
     */
    public function isMediaTarget(string $mediaType): bool
    {
        return !empty($this->target['media'])
            && !$this->isExtractedByBulkImport($mediaType);
    }

    public function isExtractedByBulkImport(string $mediaType): bool
    {
        return $this->bulkImportMappingPaths
            && $this->bulkImportMappingPaths->resolve('module:file/file.' . strtr($mediaType, ['/' => '_']) . '.jsdot.ini');
    }

    protected function isManaged(string $mediaType, bool $hasOriginal): bool
    {
        return $hasOriginal
            && in_array($mediaType, SubtitleText::MEDIA_TYPES, true)
            && ($this->isMediaTarget($mediaType) || !empty($this->target['item']));
    }

    /**
     * @param \Omeka\Entity\Resource $resource
     */
    protected function hasValue($resource, string $text): bool
    {
        foreach ($resource->getValues() as $value) {
            if ((int) $value->getProperty()->getId() === (int) $this->target['property_id']
                && $value->getValue() === $text
            ) {
                return true;
            }
        }
        return false;
    }
}
