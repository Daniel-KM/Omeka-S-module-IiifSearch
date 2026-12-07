<?php declare(strict_types=1);

namespace IiifSearch\Job;

use Omeka\Api\Representation\AbstractResourceEntityRepresentation;
use Omeka\Job\AbstractJob;

/**
 * Store the text of the subtitles (WebVTT, SubRip) in the raw text property.
 *
 * The property and the targets are the ones of the raw text of the ocr.
 */
class ExtractSubtitles extends AbstractJob
{
    public function perform(): void
    {
        $services = $this->getServiceLocator();
        $settings = $services->get('Omeka\Settings');
        $api = $services->get('Omeka\ApiManager');
        $logger = $services->get('Omeka\Logger');

        $subtitleText = $services->get('ViewHelperManager')->get('iiifSearchSubtitleText');
        $target = $subtitleText->target();
        if (!$target) {
            return;
        }

        $itemIds = array_filter(array_map('intval', preg_split('~[\s,]+~', (string) $this->getArg('item_ids'))));
        foreach (array_unique($itemIds) as $itemId) {
            if ($this->shouldStop()) {
                return;
            }
            try {
                /** @var \Omeka\Api\Representation\ItemRepresentation $item */
                $item = $api->read('items', $itemId)->getContent();
            } catch (\Omeka\Api\Exception\NotFoundException $e) {
                continue;
            }
            foreach ($subtitleText->medias($item) as $media) {
                $text = $subtitleText->text($media);
                if ($text === '') {
                    continue;
                }
                $language = $subtitleText->language($media);
                if ($subtitleText->isMediaTarget((string) $media->mediaType())) {
                    $this->storeText($media, $text, $language, $target);
                }
                if ($target['item']) {
                    $this->storeText($item, $text, $language, $target);
                }
                $logger->info(
                    'Item #{item_id}: text of the subtitles of media #{media_id} stored.', // @translate
                    ['item_id' => $itemId, 'media_id' => $media->id()]
                );
            }
        }
    }

    protected function storeText(AbstractResourceEntityRepresentation $resource, string $text, ?string $language, array $target): void
    {
        foreach ($resource->value($target['term'], ['all' => true]) as $value) {
            if ($value->value() === $text) {
                return;
            }
        }
        $isPublic = $target['visibility'] === 'private'
            ? false
            : ($target['visibility'] !== 'access' || $resource->isPublic());
        $this->getServiceLocator()->get('Omeka\ApiManager')->update(
            $resource->resourceName(),
            $resource->id(),
            [$target['term'] => [[
                'type' => 'literal',
                'property_id' => $target['property_id'],
                '@value' => $text,
                '@language' => $language,
                'is_public' => $isPublic,
            ]]],
            [],
            ['isPartial' => true, 'collectionAction' => 'append']
        );
    }
}
