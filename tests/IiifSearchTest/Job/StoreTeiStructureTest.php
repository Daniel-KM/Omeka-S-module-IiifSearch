<?php declare(strict_types=1);

namespace IiifSearchTest\Job;

use CommonTest\AbstractHttpControllerTestCase;
use IiifSearch\Job\ExtractOcr;

/**
 * Storing the table of contents must keep the other values of the item: a
 * partial update with "replace" removes them all.
 */
class StoreTeiStructureTest extends AbstractHttpControllerTestCase
{
    protected $itemId;

    protected $tocId;

    public function setUp(): void
    {
        parent::setUp();
        $this->loginAsAdmin();
        $easyMeta = $this->getApplicationServiceLocator()->get('Common\EasyMeta');
        $this->tocId = $easyMeta->propertyId('dcterms:tableOfContents');
        $this->itemId = (int) $this->api()->create('items', [
            'dcterms:title' => [['type' => 'literal', 'property_id' => $easyMeta->propertyId('dcterms:title'), '@value' => 'Ordonnance']],
            'dcterms:identifier' => [['type' => 'literal', 'property_id' => $easyMeta->propertyId('dcterms:identifier'), '@value' => 'FCL15002']],
            'dcterms:tableOfContents' => [
                ['type' => 'literal', 'property_id' => $this->tocId, '@value' => 'Manual table'],
                ['type' => 'literal', 'property_id' => $this->tocId, '@value' => "tei0, Old, , tei1\ntei1, Old section, 1, 1"],
            ],
        ])->getContent()->id();
    }

    public function tearDown(): void
    {
        $this->loginAsAdmin();
        $this->api()->delete('items', $this->itemId);
        parent::tearDown();
    }

    public function testOtherValuesAreKept(): void
    {
        $services = $this->getApplicationServiceLocator();
        $structure = "tei0, Ordonnance, , tei1\ntei1, TITRE I, 9, 9";
        $services->get('ViewHelperManager')->setAllowOverride(true);
        $services->get('ViewHelperManager')->setService('iiifSearchTeiStructure', new class($structure) {
            protected $structure;

            public function __construct(string $structure)
            {
                $this->structure = $structure;
            }

            public function __invoke($item): ?string
            {
                return $this->structure;
            }
        });

        $job = (new \ReflectionClass(ExtractOcr::class))->newInstanceWithoutConstructor();
        foreach ([
            'serviceLocator' => $services,
            'api' => $services->get('Omeka\ApiManager'),
            'teiStructureTerm' => 'dcterms:tableOfContents',
            'teiStructurePropertyId' => $this->tocId,
        ] as $name => $value) {
            $property = new \ReflectionProperty(get_class($job), $name);
            $property->setAccessible(true);
            $property->setValue($job, $value);
        }
        $item = $this->api()->read('items', $this->itemId)->getContent();
        $method = new \ReflectionMethod($job, 'storeTeiStructure');
        $method->setAccessible(true);
        $method->invoke($job, $item);

        $item = $this->api()->read('items', $this->itemId)->getContent();
        $this->assertSame('Ordonnance', (string) $item->value('dcterms:title'));
        $this->assertSame('FCL15002', (string) $item->value('dcterms:identifier'));
        $tocs = array_map('strval', $item->value('dcterms:tableOfContents', ['all' => true]));
        $this->assertSame(['Manual table', $structure], $tocs);
    }
}
