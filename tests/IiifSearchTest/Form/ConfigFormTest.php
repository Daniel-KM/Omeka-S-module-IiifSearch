<?php declare(strict_types=1);

namespace IiifSearchTest\Form;

use CommonTest\AbstractHttpControllerTestCase;
use Omeka\Module\Manager as ModuleManager;

/**
 * The recommended property for the raw text depends on the module ExtractText.
 */
class ConfigFormTest extends AbstractHttpControllerTestCase
{
    public function setUp(): void
    {
        parent::setUp();
        $this->loginAsAdmin();
    }

    public function testRecommendedPropertyWithoutExtractText(): void
    {
        // The application is rebuilt on dispatch, so the state is set in the
        // database.
        $connection = $this->getApplicationServiceLocator()->get('Omeka\Connection');
        $isActive = (int) $connection->fetchOne('SELECT `is_active` FROM `module` WHERE `id` = "ExtractText"');
        $connection->executeStatement('UPDATE `module` SET `is_active` = 0 WHERE `id` = "ExtractText"');
        try {
            $html = $this->configFormHtml();
        } finally {
            $this->getApplicationServiceLocator()->get('Omeka\Connection')
                ->executeStatement('UPDATE `module` SET `is_active` = ? WHERE `id` = "ExtractText"', [$isActive]);
        }
        $this->assertStringContainsString('The recommended value is "bibo:content".', $html);
        $this->assertStringNotContainsString('the property of the module Extract Text', $html);
    }

    public function testRecommendedPropertyWithExtractText(): void
    {
        $module = $this->getApplicationServiceLocator()->get('Omeka\ModuleManager')->getModule('ExtractText');
        if (!$module || $module->getState() !== ModuleManager::STATE_ACTIVE) {
            $this->markTestSkipped('The module ExtractText is not active.');
        }
        $html = $this->configFormHtml();
        $this->assertStringContainsString('The recommended values are "bibo:content" or "extracttext:extracted_text", the property of the module Extract Text.', $html);
    }

    protected function configFormHtml(): string
    {
        $this->dispatch('/admin/module/configure', 'GET', ['id' => 'IiifSearch']);
        $this->assertResponseStatusCode(200);
        return html_entity_decode($this->getResponse()->getContent(), ENT_QUOTES | ENT_HTML5);
    }
}
