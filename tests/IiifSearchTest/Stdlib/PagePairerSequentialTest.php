<?php declare(strict_types=1);

namespace IiifSearchTest\Stdlib;

use IiifSearch\Stdlib\PagePairer;
use IiifSearch\Stdlib\PageSource;
use Omeka\Api\Representation\ItemRepresentation;
use PHPUnit\Framework\TestCase;

class PagePairerSequentialTest extends TestCase
{
    protected string $dir;

    protected function setUp(): void
    {
        $this->dir = sys_get_temp_dir() . '/iiifsearch-pairer-' . uniqid();
        mkdir($this->dir);
    }

    protected function tearDown(): void
    {
        array_map('unlink', glob($this->dir . '/*'));
        rmdir($this->dir);
    }

    /**
     * A bis page repeating the previous one without own image is skipped.
     */
    public function testRepeatedPageWithoutImageSkipped(): void
    {
        $result = $this->pair(['one', 'two', 'two', 'three'], [[10, 20], [11, 20], [12, 20]]);
        $this->assertSame([1 => 1, 2 => 2, 3 => null, 4 => 3], $result);
    }

    /**
     * A bis page with its own image, a copy of the previous one, is kept.
     */
    public function testRepeatedPageWithRepeatedImageKept(): void
    {
        $result = $this->pair(['one', 'two', 'two', 'three'], [[10, 20], [11, 20], [11, 20]]);
        $this->assertSame([1 => 1, 2 => 2, 3 => 3, 4 => null], $result);
    }

    public function testSameCountUnchanged(): void
    {
        $result = $this->pair(['one', 'two', 'two'], [[10, 20], [11, 20], [12, 20]]);
        $this->assertSame([1 => 1, 2 => 2, 3 => 3], $result);
    }

    /**
     * @return array<int, ?int> Image id by page.
     */
    protected function pair(array $texts, array $dimensions): array
    {
        $sources = [];
        foreach ($texts as $index => $text) {
            $filepath = sprintf('%s/%d.xml', $this->dir, $index + 1);
            file_put_contents($filepath, '<alto><Layout><Page><String CONTENT="' . $text . '"/></Page></Layout></alto>');
            $source = (new \ReflectionClass(PageSource::class))->newInstanceWithoutConstructor();
            $source->index = $index + 1;
            $source->filepath = $filepath;
            $sources[] = $source;
        }
        $images = [];
        foreach ($dimensions as $index => $size) {
            $images[] = new class($index + 1, $size) {
                public function __construct(public int $id, public array $size)
                {
                }
            };
        }
        $pairer = new class() extends PagePairer {
            protected function isDuplicateImage(array $images, int $index): bool
            {
                return $index > 0
                    && isset($images[$index], $images[$index - 1])
                    && $images[$index]->size === $images[$index - 1]->size;
            }
        };
        $method = new \ReflectionMethod($pairer, 'layerSequential');
        $method->setAccessible(true);
        $item = (new \ReflectionClass(ItemRepresentation::class))->newInstanceWithoutConstructor();
        $result = $method->invoke($pairer, $item, $sources, $images);
        return array_map(fn ($image) => $image ? $image->id : null, $result->matches);
    }
}
