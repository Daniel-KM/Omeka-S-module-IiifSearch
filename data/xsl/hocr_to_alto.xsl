<?xml version="1.0" encoding="UTF-8"?>
<!--
    Convert an hOCR (HTML produced by tesseract, ocropus, kraken, etc.) into
    a standard ALTO (v4) XML.

    Only basic features used by IIIF search and highlighting are emitted:
    Page, PrintSpace, TextBlock, TextLine, String. Confidence and other
    hOCR hints are ignored.

    The input is expected to have been normalized via PHP DOMDocument::loadHTML
    so that elements are not namespaced.

    @copyright Daniel Berthereau, 2026
    @license CeCILL 2.1 https://cecill.info/licences/Licence_CeCILL_V2.1-fr.txt

    @version 0.1.0
-->

<xsl:stylesheet version="1.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns="http://www.loc.gov/standards/alto/ns-v4#">

    <xsl:output method="xml" indent="yes" encoding="UTF-8" omit-xml-declaration="no"/>

    <xsl:strip-space elements="*"/>

    <!-- ============================================================== -->
    <!-- Root -->
    <!-- ============================================================== -->

    <xsl:template match="/">
        <alto xmlns="http://www.loc.gov/standards/alto/ns-v4#">
            <Description>
                <MeasurementUnit>pixel</MeasurementUnit>
            </Description>
            <Layout>
                <xsl:apply-templates select="//*[contains(concat(' ', @class, ' '), ' ocr_page ')]"/>
            </Layout>
        </alto>
    </xsl:template>

    <!-- ============================================================== -->
    <!-- ocr_page -> Page -->
    <!-- ============================================================== -->

    <xsl:template match="*[contains(concat(' ', @class, ' '), ' ocr_page ')]">
        <xsl:variable name="bbox" select="substring-before(concat(substring-after(@title, 'bbox '), ';'), ';')"/>
        <xsl:variable name="x1" select="substring-before($bbox, ' ')"/>
        <xsl:variable name="r1" select="substring-after($bbox, ' ')"/>
        <xsl:variable name="y1" select="substring-before($r1, ' ')"/>
        <xsl:variable name="r2" select="substring-after($r1, ' ')"/>
        <xsl:variable name="x2" select="substring-before($r2, ' ')"/>
        <xsl:variable name="y2" select="substring-after($r2, ' ')"/>
        <xsl:variable name="w" select="number($x2) - number($x1)"/>
        <xsl:variable name="h" select="number($y2) - number($y1)"/>
        <xsl:variable name="imgSeg" select="normalize-space(substring-before(concat(substring-after(@title, 'image '), ';'), ';'))"/>
        <Page>
            <xsl:attribute name="ID"><xsl:value-of select="@id"/></xsl:attribute>
            <xsl:attribute name="PHYSICAL_IMG_NR"><xsl:value-of select="position()"/></xsl:attribute>
            <xsl:attribute name="WIDTH"><xsl:value-of select="$w"/></xsl:attribute>
            <xsl:attribute name="HEIGHT"><xsl:value-of select="$h"/></xsl:attribute>
            <xsl:if test="$imgSeg != ''">
                <xsl:attribute name="PAGECLASS"><xsl:value-of select="translate($imgSeg, '&quot;', '')"/></xsl:attribute>
            </xsl:if>
            <PrintSpace>
                <xsl:attribute name="HPOS"><xsl:value-of select="$x1"/></xsl:attribute>
                <xsl:attribute name="VPOS"><xsl:value-of select="$y1"/></xsl:attribute>
                <xsl:attribute name="WIDTH"><xsl:value-of select="$w"/></xsl:attribute>
                <xsl:attribute name="HEIGHT"><xsl:value-of select="$h"/></xsl:attribute>
                <xsl:apply-templates select=".//*[contains(concat(' ', @class, ' '), ' ocr_carea ')]"/>
                <!-- Some hocr lack ocr_carea wrapping; pick lines directly when no carea was matched. -->
                <xsl:if test="not(.//*[contains(concat(' ', @class, ' '), ' ocr_carea ')])">
                    <TextBlock>
                        <xsl:attribute name="ID"><xsl:value-of select="concat(@id, '_block')"/></xsl:attribute>
                        <xsl:attribute name="HPOS"><xsl:value-of select="$x1"/></xsl:attribute>
                        <xsl:attribute name="VPOS"><xsl:value-of select="$y1"/></xsl:attribute>
                        <xsl:attribute name="WIDTH"><xsl:value-of select="$w"/></xsl:attribute>
                        <xsl:attribute name="HEIGHT"><xsl:value-of select="$h"/></xsl:attribute>
                        <xsl:apply-templates select=".//*[contains(concat(' ', @class, ' '), ' ocr_line ')]"/>
                    </TextBlock>
                </xsl:if>
            </PrintSpace>
        </Page>
    </xsl:template>

    <!-- ============================================================== -->
    <!-- ocr_carea -> TextBlock -->
    <!-- ============================================================== -->

    <xsl:template match="*[contains(concat(' ', @class, ' '), ' ocr_carea ')]">
        <TextBlock>
            <xsl:attribute name="ID"><xsl:value-of select="@id"/></xsl:attribute>
            <xsl:call-template name="emit-bbox">
                <xsl:with-param name="title" select="@title"/>
            </xsl:call-template>
            <xsl:apply-templates select=".//*[contains(concat(' ', @class, ' '), ' ocr_line ')]"/>
        </TextBlock>
    </xsl:template>

    <!-- ============================================================== -->
    <!-- ocr_line -> TextLine -->
    <!-- ============================================================== -->

    <xsl:template match="*[contains(concat(' ', @class, ' '), ' ocr_line ')]">
        <TextLine>
            <xsl:attribute name="ID"><xsl:value-of select="@id"/></xsl:attribute>
            <xsl:call-template name="emit-bbox">
                <xsl:with-param name="title" select="@title"/>
            </xsl:call-template>
            <xsl:variable name="words" select=".//*[contains(concat(' ', @class, ' '), ' ocrx_word ')]"/>
            <xsl:choose>
                <xsl:when test="$words">
                    <xsl:apply-templates select="$words"/>
                </xsl:when>
                <!-- A line without words (eScriptorium, kraken): split its text. -->
                <xsl:when test="normalize-space(.) != ''">
                    <xsl:variable name="seg" select="substring-before(concat(substring-after(@title, 'bbox '), ';'), ';')"/>
                    <xsl:variable name="r1" select="substring-after($seg, ' ')"/>
                    <xsl:variable name="r2" select="substring-after($r1, ' ')"/>
                    <xsl:variable name="x1" select="number(substring-before($seg, ' '))"/>
                    <xsl:variable name="y1" select="number(substring-before($r1, ' '))"/>
                    <xsl:variable name="x2" select="number(substring-before($r2, ' '))"/>
                    <xsl:variable name="y2" select="number(substring-after($r2, ' '))"/>
                    <xsl:call-template name="split">
                        <xsl:with-param name="string" select="normalize-space(.)"/>
                        <xsl:with-param name="left" select="$x1"/>
                        <xsl:with-param name="top" select="$y1"/>
                        <xsl:with-param name="height" select="$y2 - $y1"/>
                        <xsl:with-param name="size_character" select="($x2 - $x1) div string-length(normalize-space(.))"/>
                    </xsl:call-template>
                </xsl:when>
            </xsl:choose>
        </TextLine>
    </xsl:template>

    <!-- ============================================================== -->
    <!-- ocrx_word -> String -->
    <!-- ============================================================== -->

    <xsl:template match="*[contains(concat(' ', @class, ' '), ' ocrx_word ')]">
        <String>
            <xsl:attribute name="ID"><xsl:value-of select="@id"/></xsl:attribute>
            <xsl:call-template name="emit-bbox">
                <xsl:with-param name="title" select="@title"/>
            </xsl:call-template>
            <xsl:attribute name="CONTENT"><xsl:value-of select="normalize-space(.)"/></xsl:attribute>
        </String>
    </xsl:template>

    <!-- ============================================================== -->
    <!-- Helper: parse bbox from title and emit HPOS/VPOS/WIDTH/HEIGHT. -->
    <!-- ============================================================== -->

    <xsl:template name="emit-bbox">
        <xsl:param name="title"/>
        <xsl:variable name="seg" select="substring-before(concat(substring-after($title, 'bbox '), ';'), ';')"/>
        <xsl:variable name="x1" select="substring-before($seg, ' ')"/>
        <xsl:variable name="r1" select="substring-after($seg, ' ')"/>
        <xsl:variable name="y1" select="substring-before($r1, ' ')"/>
        <xsl:variable name="r2" select="substring-after($r1, ' ')"/>
        <xsl:variable name="x2" select="substring-before($r2, ' ')"/>
        <xsl:variable name="y2" select="substring-after($r2, ' ')"/>
        <xsl:attribute name="HPOS"><xsl:value-of select="$x1"/></xsl:attribute>
        <xsl:attribute name="VPOS"><xsl:value-of select="$y1"/></xsl:attribute>
        <xsl:attribute name="WIDTH"><xsl:value-of select="number($x2) - number($x1)"/></xsl:attribute>
        <xsl:attribute name="HEIGHT"><xsl:value-of select="number($y2) - number($y1)"/></xsl:attribute>
    </xsl:template>

    <!-- Same as in page_to_alto.xsl. The string is normalized. -->
    <xsl:template name="split">
        <xsl:param name="string"/>
        <xsl:param name="left" select="0"/>
        <xsl:param name="top" select="0"/>
        <xsl:param name="height" select="0"/>
        <xsl:param name="size_character" select="0"/>
        <xsl:if test="string-length($string) > 0">
            <xsl:variable name="has_space" select="contains($string, ' ')"/>
            <xsl:variable name="current_word" select="substring-before(concat($string, ' '), ' ')"/>
            <xsl:variable name="current_width" select="string-length($current_word) * $size_character"/>
            <String HPOS="{floor($left)}" VPOS="{floor($top)}" WIDTH="{round($current_width)}" HEIGHT="{ceiling($height)}" CONTENT="{$current_word}"/>
            <xsl:if test="$has_space">
                <SP HPOS="{floor($left + $current_width)}" VPOS="{floor($top)}" WIDTH="{round($size_character)}"/>
            </xsl:if>
            <xsl:call-template name="split">
                <xsl:with-param name="string" select="substring-after($string, ' ')"/>
                <xsl:with-param name="left" select="$left + (string-length($current_word) + $has_space) * $size_character"/>
                <xsl:with-param name="top" select="$top"/>
                <xsl:with-param name="height" select="$height"/>
                <xsl:with-param name="size_character" select="$size_character"/>
            </xsl:call-template>
        </xsl:if>
    </xsl:template>

</xsl:stylesheet>
