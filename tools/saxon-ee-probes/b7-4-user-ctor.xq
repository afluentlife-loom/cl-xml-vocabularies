(: B7.4: user-type constructors and identity in XQuery — must agree
   with the XSLT-side B3 answers. :)
import schema namespace s = "http://probe.example/s1" at "probe-s1.xsd";
<r probe="B7.4"
   ctorIdentity="{s:hatsize(7) instance of s:hatsize}"
   derivesToInt="{s:hatsize(7) instance of xs:integer}"
   arithStrips="{(s:hatsize(7) + 1) instance of s:hatsize}"/>
