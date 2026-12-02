<?xml version="1.0" encoding="UTF-8"?>
<!-- tools/make-xpr.xsl — generate an oXygen project (.xpr) from a small
     declaration.

     RUN THROUGH THIS ENGINE, deliberately: tools/make-xpr.sh drives it
     with bin/cl-xslt, so the generator is itself a workload for the
     thing it configures oXygen to run. If the engine cannot emit an
     oXygen project, that is worth finding out here rather than in a
     spec transform.

     THE FORMAT IS COPIED, NOT INFERRED. Every field below, its ORDER,
     and its default are taken from a .xpr oXygen itself wrote. That is
     the lesson of the custom-engine arc: the option format was inferred
     from oxygen.jar, was wrong, and oXygen accepted the file in silence.
     tools/make-xpr-verify.sh checks this still reproduces oXygen's own
     project semantically.

     A GENERATED .xpr IS WRITE-ONLY FROM OUR SIDE. oXygen owns the file
     it opens and rewrites it on exit — observed twice: it dropped 182
     lines of scenario config from specs.xpr mid-session, and it dropped
     an entry from its global options. So the driver refuses to overwrite
     a project oXygen is holding, and the generated file gets a distinct
     name; edits made in oXygen's UI do NOT flow back here. -->
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    exclude-result-prefixes="xs"
    version="3.0">

  <xsl:output method="xml" indent="yes" encoding="UTF-8"/>

  <!-- A scenario's 27 fields, in oXygen's own order. Everything not
       supplied by the declaration is a constant here because oXygen
       writes it whether or not it means anything for an XSL scenario
       (the fOP* fields are the obvious example). -->
  <xsl:template name="scenario">
    <xsl:param name="name"/>
    <xsl:param name="xsl"/>
    <xsl:param name="engine"/>
    <xsl:param name="output"/>
    <scenario>
      <field name="advancedOptionsMap"><null/></field>
      <field name="name"><String><xsl:value-of select="$name"/></String></field>
      <field name="baseURL"><String/></field>
      <field name="footerURL"><String/></field>
      <field name="fOPMethod"><String>pdf</String></field>
      <field name="fOProcessorName"><String>Apache FOP</String></field>
      <field name="headerURL"><String/></field>
      <field name="inputXSLURL"><String><xsl:value-of select="$xsl"/></String></field>
      <field name="inputXMLURL"><String>$<xsl:text/>{currentFileURL}</String></field>
      <field name="defaultScenario"><Boolean>false</Boolean></field>
      <field name="isFOPPerforming"><Boolean>false</Boolean></field>
      <field name="type"><String>XSL</String></field>
      <field name="saveAs"><Boolean>true</Boolean></field>
      <field name="openInBrowser"><Boolean>false</Boolean></field>
      <field name="outputResource"><String><xsl:value-of select="$output"/></String></field>
      <field name="openOtherLocationInBrowser"><Boolean>false</Boolean></field>
      <field name="locationToOpenInBrowserURL"><null/></field>
      <field name="openInEditor"><Boolean>true</Boolean></field>
      <field name="showInHTMLPane"><Boolean>false</Boolean></field>
      <field name="showInXMLPane"><Boolean>false</Boolean></field>
      <field name="showInSVGPane"><Boolean>false</Boolean></field>
      <field name="showInResultSetPane"><Boolean>false</Boolean></field>
      <field name="useXSLTInput"><Boolean>true</Boolean></field>
      <field name="xsltParams"><list/></field>
      <field name="cascadingStylesheets"><String-array/></field>
      <field name="xslTransformer"><String><xsl:value-of select="$engine"/></String></field>
      <field name="extensionURLs"><String-array/></field>
    </scenario>
  </xsl:template>

  <xsl:template match="/xpr-project">
    <xsl:variable name="scenarios" select="scenario"/>
    <project>
      <meta>
        <!-- The project file excludes itself from its own tree, which is
             what oXygen writes; \Q…\E is its literal-quoting convention. -->
        <filters directoryPatterns="" filePatterns="\Q{@name}.xpr\E"
                 positiveFilePatterns="" showHiddenFiles="false"/>
        <options>
          <serialized xml:space="preserve">
            <serializableOrderedMap>
              <entry>
                <String>scenario.associations</String>
                <scenarioAssociation-array>
                  <xsl:for-each select="associate">
                    <xsl:variable name="only" select="tokenize(@scenarios, ';')[normalize-space()]"/>
                    <xsl:variable name="mine"
                        select="if (exists($only))
                                then $scenarios[@name = $only]
                                else $scenarios"/>
                    <scenarioAssociation>
                      <field name="url"><String><xsl:value-of select="@url"/></String></field>
                      <field name="scenarioIds">
                        <list>
                          <xsl:for-each select="$mine">
                            <String><xsl:value-of select="@name"/></String>
                          </xsl:for-each>
                        </list>
                      </field>
                      <field name="scenarioTypes">
                        <list>
                          <xsl:for-each select="$mine"><String>XSL</String></xsl:for-each>
                        </list>
                      </field>
                      <!-- Byte 2 = the scenario lives in the PROJECT, not
                           in global options. Every scenario this emits is
                           project-stored, so this is 2 for all of them. -->
                      <field name="scenarioStorageLocations">
                        <list>
                          <xsl:for-each select="$mine"><Byte>2</Byte></xsl:for-each>
                        </list>
                      </field>
                    </scenarioAssociation>
                  </xsl:for-each>
                </scenarioAssociation-array>
              </entry>
              <entry>
                <String>scenarios</String>
                <scenario-array>
                  <xsl:for-each select="$scenarios">
                    <xsl:call-template name="scenario">
                      <xsl:with-param name="name" select="@name"/>
                      <xsl:with-param name="xsl" select="@xsl"/>
                      <xsl:with-param name="engine" select="@engine"/>
                      <xsl:with-param name="output" select="@output"/>
                    </xsl:call-template>
                  </xsl:for-each>
                </scenario-array>
              </entry>
            </serializableOrderedMap>
          </serialized>
        </options>
      </meta>
      <projectTree name="{@name}.xpr">
        <folder path="{(@folder, '.')[1]}"/>
      </projectTree>
    </project>
  </xsl:template>

</xsl:stylesheet>
