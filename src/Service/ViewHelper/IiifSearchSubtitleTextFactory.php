<?php declare(strict_types=1);

namespace IiifSearch\Service\ViewHelper;

use IiifSearch\View\Helper\IiifSearchSubtitleText;
use Laminas\ServiceManager\Factory\FactoryInterface;
use Omeka\Module\Manager as ModuleManager;
use Psr\Container\ContainerInterface;

class IiifSearchSubtitleTextFactory implements FactoryInterface
{
    public function __invoke(ContainerInterface $services, $requestedName, ?array $options = null)
    {
        $settings = $services->get('Omeka\Settings');

        // The subtitles are stored in the source resource ("pdf") and/or the
        // item, like the raw text of the ocr.
        $stores = array_intersect($settings->get('iiifsearch_extract_content_store') ?: [], ['item', 'pdf']);
        $term = $settings->get('iiifsearch_extract_content_property');
        $propertyId = $stores && $term ? $services->get('Common\EasyMeta')->propertyId($term) : null;
        $target = $propertyId
            ? [
                'term' => $term,
                'property_id' => $propertyId,
                'language' => $settings->get('iiifsearch_extract_content_language') ?: null,
                'visibility' => (string) $settings->get('iiifsearch_extract_content_visibility', 'public'),
                'item' => in_array('item', $stores, true),
                'media' => in_array('pdf', $stores, true),
            ]
            : null;

        $module = $services->get('Omeka\ModuleManager')->getModule('BulkImport');
        $bulkImportMappingPaths = $module
            && $module->getState() === ModuleManager::STATE_ACTIVE
            && $settings->get('bulkimport_extract_metadata')
            && $services->has('Mapper\MappingPaths')
            ? $services->get('Mapper\MappingPaths')
            : null;

        $config = $services->get('Config');
        return new IiifSearchSubtitleText(
            $target,
            $config['file_store']['local']['base_path'] ?: (OMEKA_PATH . '/files'),
            $bulkImportMappingPaths
        );
    }
}
