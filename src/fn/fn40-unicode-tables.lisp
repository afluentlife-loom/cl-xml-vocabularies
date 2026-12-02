;;;; fn40-unicode-tables.lisp — GENERATED FILE, DO NOT HAND-EDIT.
;;;;
;;;; Re-generate with: tools/fn40-unicode-tables.sh, which fetches its
;;;; sources and refuses any whose SHA-256 is not the pinned one, and writes
;;;; src/dom/html5-character-references.lisp beside this file.
;;;;
;;;;   Unicode 15.1.0 GraphemeBreakProperty.txt, emoji-data.txt and
;;;;   DerivedCoreProperties.txt — UAX #29's extended grapheme cluster
;;;;   properties, for F&O 4.0 fn:graphemes.
;;;;
;;;; Each range table is a flat simple-vector, sorted: START END CLASS
;;;; triples (or START END pairs for a boolean property), for a binary
;;;; search. 1371 Grapheme_Cluster_Break ranges, 78 Extended_Pictographic,
;;;; 201 Indic_Conjunct_Break.

(in-package #:cl-xml-vocabularies/fn)

(defparameter +grapheme-cluster-break-ranges+
  #(#x0 #x9 :control #xA #xA :lf #xB #xC :control #xD #xD :cr
    #xE #x1F :control #x7F #x9F :control #xAD #xAD :control #x300 #x36F :extend
    #x483 #x489 :extend #x591 #x5BD :extend #x5BF #x5BF :extend #x5C1 #x5C2 :extend
    #x5C4 #x5C5 :extend #x5C7 #x5C7 :extend #x600 #x605 :prepend #x610 #x61A :extend
    #x61C #x61C :control #x64B #x65F :extend #x670 #x670 :extend #x6D6 #x6DC :extend
    #x6DD #x6DD :prepend #x6DF #x6E4 :extend #x6E7 #x6E8 :extend #x6EA #x6ED :extend
    #x70F #x70F :prepend #x711 #x711 :extend #x730 #x74A :extend #x7A6 #x7B0 :extend
    #x7EB #x7F3 :extend #x7FD #x7FD :extend #x816 #x819 :extend #x81B #x823 :extend
    #x825 #x827 :extend #x829 #x82D :extend #x859 #x85B :extend #x890 #x891 :prepend
    #x898 #x89F :extend #x8CA #x8E1 :extend #x8E2 #x8E2 :prepend #x8E3 #x902 :extend
    #x903 #x903 :spacingmark #x93A #x93A :extend #x93B #x93B :spacingmark #x93C #x93C :extend
    #x93E #x940 :spacingmark #x941 #x948 :extend #x949 #x94C :spacingmark #x94D #x94D :extend
    #x94E #x94F :spacingmark #x951 #x957 :extend #x962 #x963 :extend #x981 #x981 :extend
    #x982 #x983 :spacingmark #x9BC #x9BC :extend #x9BE #x9BE :extend #x9BF #x9C0 :spacingmark
    #x9C1 #x9C4 :extend #x9C7 #x9C8 :spacingmark #x9CB #x9CC :spacingmark #x9CD #x9CD :extend
    #x9D7 #x9D7 :extend #x9E2 #x9E3 :extend #x9FE #x9FE :extend #xA01 #xA02 :extend
    #xA03 #xA03 :spacingmark #xA3C #xA3C :extend #xA3E #xA40 :spacingmark #xA41 #xA42 :extend
    #xA47 #xA48 :extend #xA4B #xA4D :extend #xA51 #xA51 :extend #xA70 #xA71 :extend
    #xA75 #xA75 :extend #xA81 #xA82 :extend #xA83 #xA83 :spacingmark #xABC #xABC :extend
    #xABE #xAC0 :spacingmark #xAC1 #xAC5 :extend #xAC7 #xAC8 :extend #xAC9 #xAC9 :spacingmark
    #xACB #xACC :spacingmark #xACD #xACD :extend #xAE2 #xAE3 :extend #xAFA #xAFF :extend
    #xB01 #xB01 :extend #xB02 #xB03 :spacingmark #xB3C #xB3C :extend #xB3E #xB3F :extend
    #xB40 #xB40 :spacingmark #xB41 #xB44 :extend #xB47 #xB48 :spacingmark #xB4B #xB4C :spacingmark
    #xB4D #xB4D :extend #xB55 #xB57 :extend #xB62 #xB63 :extend #xB82 #xB82 :extend
    #xBBE #xBBE :extend #xBBF #xBBF :spacingmark #xBC0 #xBC0 :extend #xBC1 #xBC2 :spacingmark
    #xBC6 #xBC8 :spacingmark #xBCA #xBCC :spacingmark #xBCD #xBCD :extend #xBD7 #xBD7 :extend
    #xC00 #xC00 :extend #xC01 #xC03 :spacingmark #xC04 #xC04 :extend #xC3C #xC3C :extend
    #xC3E #xC40 :extend #xC41 #xC44 :spacingmark #xC46 #xC48 :extend #xC4A #xC4D :extend
    #xC55 #xC56 :extend #xC62 #xC63 :extend #xC81 #xC81 :extend #xC82 #xC83 :spacingmark
    #xCBC #xCBC :extend #xCBE #xCBE :spacingmark #xCBF #xCBF :extend #xCC0 #xCC1 :spacingmark
    #xCC2 #xCC2 :extend #xCC3 #xCC4 :spacingmark #xCC6 #xCC6 :extend #xCC7 #xCC8 :spacingmark
    #xCCA #xCCB :spacingmark #xCCC #xCCD :extend #xCD5 #xCD6 :extend #xCE2 #xCE3 :extend
    #xCF3 #xCF3 :spacingmark #xD00 #xD01 :extend #xD02 #xD03 :spacingmark #xD3B #xD3C :extend
    #xD3E #xD3E :extend #xD3F #xD40 :spacingmark #xD41 #xD44 :extend #xD46 #xD48 :spacingmark
    #xD4A #xD4C :spacingmark #xD4D #xD4D :extend #xD4E #xD4E :prepend #xD57 #xD57 :extend
    #xD62 #xD63 :extend #xD81 #xD81 :extend #xD82 #xD83 :spacingmark #xDCA #xDCA :extend
    #xDCF #xDCF :extend #xDD0 #xDD1 :spacingmark #xDD2 #xDD4 :extend #xDD6 #xDD6 :extend
    #xDD8 #xDDE :spacingmark #xDDF #xDDF :extend #xDF2 #xDF3 :spacingmark #xE31 #xE31 :extend
    #xE33 #xE33 :spacingmark #xE34 #xE3A :extend #xE47 #xE4E :extend #xEB1 #xEB1 :extend
    #xEB3 #xEB3 :spacingmark #xEB4 #xEBC :extend #xEC8 #xECE :extend #xF18 #xF19 :extend
    #xF35 #xF35 :extend #xF37 #xF37 :extend #xF39 #xF39 :extend #xF3E #xF3F :spacingmark
    #xF71 #xF7E :extend #xF7F #xF7F :spacingmark #xF80 #xF84 :extend #xF86 #xF87 :extend
    #xF8D #xF97 :extend #xF99 #xFBC :extend #xFC6 #xFC6 :extend #x102D #x1030 :extend
    #x1031 #x1031 :spacingmark #x1032 #x1037 :extend #x1039 #x103A :extend #x103B #x103C :spacingmark
    #x103D #x103E :extend #x1056 #x1057 :spacingmark #x1058 #x1059 :extend #x105E #x1060 :extend
    #x1071 #x1074 :extend #x1082 #x1082 :extend #x1084 #x1084 :spacingmark #x1085 #x1086 :extend
    #x108D #x108D :extend #x109D #x109D :extend #x1100 #x115F :l #x1160 #x11A7 :v
    #x11A8 #x11FF :t #x135D #x135F :extend #x1712 #x1714 :extend #x1715 #x1715 :spacingmark
    #x1732 #x1733 :extend #x1734 #x1734 :spacingmark #x1752 #x1753 :extend #x1772 #x1773 :extend
    #x17B4 #x17B5 :extend #x17B6 #x17B6 :spacingmark #x17B7 #x17BD :extend #x17BE #x17C5 :spacingmark
    #x17C6 #x17C6 :extend #x17C7 #x17C8 :spacingmark #x17C9 #x17D3 :extend #x17DD #x17DD :extend
    #x180B #x180D :extend #x180E #x180E :control #x180F #x180F :extend #x1885 #x1886 :extend
    #x18A9 #x18A9 :extend #x1920 #x1922 :extend #x1923 #x1926 :spacingmark #x1927 #x1928 :extend
    #x1929 #x192B :spacingmark #x1930 #x1931 :spacingmark #x1932 #x1932 :extend #x1933 #x1938 :spacingmark
    #x1939 #x193B :extend #x1A17 #x1A18 :extend #x1A19 #x1A1A :spacingmark #x1A1B #x1A1B :extend
    #x1A55 #x1A55 :spacingmark #x1A56 #x1A56 :extend #x1A57 #x1A57 :spacingmark #x1A58 #x1A5E :extend
    #x1A60 #x1A60 :extend #x1A62 #x1A62 :extend #x1A65 #x1A6C :extend #x1A6D #x1A72 :spacingmark
    #x1A73 #x1A7C :extend #x1A7F #x1A7F :extend #x1AB0 #x1ACE :extend #x1B00 #x1B03 :extend
    #x1B04 #x1B04 :spacingmark #x1B34 #x1B3A :extend #x1B3B #x1B3B :spacingmark #x1B3C #x1B3C :extend
    #x1B3D #x1B41 :spacingmark #x1B42 #x1B42 :extend #x1B43 #x1B44 :spacingmark #x1B6B #x1B73 :extend
    #x1B80 #x1B81 :extend #x1B82 #x1B82 :spacingmark #x1BA1 #x1BA1 :spacingmark #x1BA2 #x1BA5 :extend
    #x1BA6 #x1BA7 :spacingmark #x1BA8 #x1BA9 :extend #x1BAA #x1BAA :spacingmark #x1BAB #x1BAD :extend
    #x1BE6 #x1BE6 :extend #x1BE7 #x1BE7 :spacingmark #x1BE8 #x1BE9 :extend #x1BEA #x1BEC :spacingmark
    #x1BED #x1BED :extend #x1BEE #x1BEE :spacingmark #x1BEF #x1BF1 :extend #x1BF2 #x1BF3 :spacingmark
    #x1C24 #x1C2B :spacingmark #x1C2C #x1C33 :extend #x1C34 #x1C35 :spacingmark #x1C36 #x1C37 :extend
    #x1CD0 #x1CD2 :extend #x1CD4 #x1CE0 :extend #x1CE1 #x1CE1 :spacingmark #x1CE2 #x1CE8 :extend
    #x1CED #x1CED :extend #x1CF4 #x1CF4 :extend #x1CF7 #x1CF7 :spacingmark #x1CF8 #x1CF9 :extend
    #x1DC0 #x1DFF :extend #x200B #x200B :control #x200C #x200C :extend #x200D #x200D :zwj
    #x200E #x200F :control #x2028 #x202E :control #x2060 #x206F :control #x20D0 #x20F0 :extend
    #x2CEF #x2CF1 :extend #x2D7F #x2D7F :extend #x2DE0 #x2DFF :extend #x302A #x302F :extend
    #x3099 #x309A :extend #xA66F #xA672 :extend #xA674 #xA67D :extend #xA69E #xA69F :extend
    #xA6F0 #xA6F1 :extend #xA802 #xA802 :extend #xA806 #xA806 :extend #xA80B #xA80B :extend
    #xA823 #xA824 :spacingmark #xA825 #xA826 :extend #xA827 #xA827 :spacingmark #xA82C #xA82C :extend
    #xA880 #xA881 :spacingmark #xA8B4 #xA8C3 :spacingmark #xA8C4 #xA8C5 :extend #xA8E0 #xA8F1 :extend
    #xA8FF #xA8FF :extend #xA926 #xA92D :extend #xA947 #xA951 :extend #xA952 #xA953 :spacingmark
    #xA960 #xA97C :l #xA980 #xA982 :extend #xA983 #xA983 :spacingmark #xA9B3 #xA9B3 :extend
    #xA9B4 #xA9B5 :spacingmark #xA9B6 #xA9B9 :extend #xA9BA #xA9BB :spacingmark #xA9BC #xA9BD :extend
    #xA9BE #xA9C0 :spacingmark #xA9E5 #xA9E5 :extend #xAA29 #xAA2E :extend #xAA2F #xAA30 :spacingmark
    #xAA31 #xAA32 :extend #xAA33 #xAA34 :spacingmark #xAA35 #xAA36 :extend #xAA43 #xAA43 :extend
    #xAA4C #xAA4C :extend #xAA4D #xAA4D :spacingmark #xAA7C #xAA7C :extend #xAAB0 #xAAB0 :extend
    #xAAB2 #xAAB4 :extend #xAAB7 #xAAB8 :extend #xAABE #xAABF :extend #xAAC1 #xAAC1 :extend
    #xAAEB #xAAEB :spacingmark #xAAEC #xAAED :extend #xAAEE #xAAEF :spacingmark #xAAF5 #xAAF5 :spacingmark
    #xAAF6 #xAAF6 :extend #xABE3 #xABE4 :spacingmark #xABE5 #xABE5 :extend #xABE6 #xABE7 :spacingmark
    #xABE8 #xABE8 :extend #xABE9 #xABEA :spacingmark #xABEC #xABEC :spacingmark #xABED #xABED :extend
    #xAC00 #xAC00 :lv #xAC01 #xAC1B :lvt #xAC1C #xAC1C :lv #xAC1D #xAC37 :lvt
    #xAC38 #xAC38 :lv #xAC39 #xAC53 :lvt #xAC54 #xAC54 :lv #xAC55 #xAC6F :lvt
    #xAC70 #xAC70 :lv #xAC71 #xAC8B :lvt #xAC8C #xAC8C :lv #xAC8D #xACA7 :lvt
    #xACA8 #xACA8 :lv #xACA9 #xACC3 :lvt #xACC4 #xACC4 :lv #xACC5 #xACDF :lvt
    #xACE0 #xACE0 :lv #xACE1 #xACFB :lvt #xACFC #xACFC :lv #xACFD #xAD17 :lvt
    #xAD18 #xAD18 :lv #xAD19 #xAD33 :lvt #xAD34 #xAD34 :lv #xAD35 #xAD4F :lvt
    #xAD50 #xAD50 :lv #xAD51 #xAD6B :lvt #xAD6C #xAD6C :lv #xAD6D #xAD87 :lvt
    #xAD88 #xAD88 :lv #xAD89 #xADA3 :lvt #xADA4 #xADA4 :lv #xADA5 #xADBF :lvt
    #xADC0 #xADC0 :lv #xADC1 #xADDB :lvt #xADDC #xADDC :lv #xADDD #xADF7 :lvt
    #xADF8 #xADF8 :lv #xADF9 #xAE13 :lvt #xAE14 #xAE14 :lv #xAE15 #xAE2F :lvt
    #xAE30 #xAE30 :lv #xAE31 #xAE4B :lvt #xAE4C #xAE4C :lv #xAE4D #xAE67 :lvt
    #xAE68 #xAE68 :lv #xAE69 #xAE83 :lvt #xAE84 #xAE84 :lv #xAE85 #xAE9F :lvt
    #xAEA0 #xAEA0 :lv #xAEA1 #xAEBB :lvt #xAEBC #xAEBC :lv #xAEBD #xAED7 :lvt
    #xAED8 #xAED8 :lv #xAED9 #xAEF3 :lvt #xAEF4 #xAEF4 :lv #xAEF5 #xAF0F :lvt
    #xAF10 #xAF10 :lv #xAF11 #xAF2B :lvt #xAF2C #xAF2C :lv #xAF2D #xAF47 :lvt
    #xAF48 #xAF48 :lv #xAF49 #xAF63 :lvt #xAF64 #xAF64 :lv #xAF65 #xAF7F :lvt
    #xAF80 #xAF80 :lv #xAF81 #xAF9B :lvt #xAF9C #xAF9C :lv #xAF9D #xAFB7 :lvt
    #xAFB8 #xAFB8 :lv #xAFB9 #xAFD3 :lvt #xAFD4 #xAFD4 :lv #xAFD5 #xAFEF :lvt
    #xAFF0 #xAFF0 :lv #xAFF1 #xB00B :lvt #xB00C #xB00C :lv #xB00D #xB027 :lvt
    #xB028 #xB028 :lv #xB029 #xB043 :lvt #xB044 #xB044 :lv #xB045 #xB05F :lvt
    #xB060 #xB060 :lv #xB061 #xB07B :lvt #xB07C #xB07C :lv #xB07D #xB097 :lvt
    #xB098 #xB098 :lv #xB099 #xB0B3 :lvt #xB0B4 #xB0B4 :lv #xB0B5 #xB0CF :lvt
    #xB0D0 #xB0D0 :lv #xB0D1 #xB0EB :lvt #xB0EC #xB0EC :lv #xB0ED #xB107 :lvt
    #xB108 #xB108 :lv #xB109 #xB123 :lvt #xB124 #xB124 :lv #xB125 #xB13F :lvt
    #xB140 #xB140 :lv #xB141 #xB15B :lvt #xB15C #xB15C :lv #xB15D #xB177 :lvt
    #xB178 #xB178 :lv #xB179 #xB193 :lvt #xB194 #xB194 :lv #xB195 #xB1AF :lvt
    #xB1B0 #xB1B0 :lv #xB1B1 #xB1CB :lvt #xB1CC #xB1CC :lv #xB1CD #xB1E7 :lvt
    #xB1E8 #xB1E8 :lv #xB1E9 #xB203 :lvt #xB204 #xB204 :lv #xB205 #xB21F :lvt
    #xB220 #xB220 :lv #xB221 #xB23B :lvt #xB23C #xB23C :lv #xB23D #xB257 :lvt
    #xB258 #xB258 :lv #xB259 #xB273 :lvt #xB274 #xB274 :lv #xB275 #xB28F :lvt
    #xB290 #xB290 :lv #xB291 #xB2AB :lvt #xB2AC #xB2AC :lv #xB2AD #xB2C7 :lvt
    #xB2C8 #xB2C8 :lv #xB2C9 #xB2E3 :lvt #xB2E4 #xB2E4 :lv #xB2E5 #xB2FF :lvt
    #xB300 #xB300 :lv #xB301 #xB31B :lvt #xB31C #xB31C :lv #xB31D #xB337 :lvt
    #xB338 #xB338 :lv #xB339 #xB353 :lvt #xB354 #xB354 :lv #xB355 #xB36F :lvt
    #xB370 #xB370 :lv #xB371 #xB38B :lvt #xB38C #xB38C :lv #xB38D #xB3A7 :lvt
    #xB3A8 #xB3A8 :lv #xB3A9 #xB3C3 :lvt #xB3C4 #xB3C4 :lv #xB3C5 #xB3DF :lvt
    #xB3E0 #xB3E0 :lv #xB3E1 #xB3FB :lvt #xB3FC #xB3FC :lv #xB3FD #xB417 :lvt
    #xB418 #xB418 :lv #xB419 #xB433 :lvt #xB434 #xB434 :lv #xB435 #xB44F :lvt
    #xB450 #xB450 :lv #xB451 #xB46B :lvt #xB46C #xB46C :lv #xB46D #xB487 :lvt
    #xB488 #xB488 :lv #xB489 #xB4A3 :lvt #xB4A4 #xB4A4 :lv #xB4A5 #xB4BF :lvt
    #xB4C0 #xB4C0 :lv #xB4C1 #xB4DB :lvt #xB4DC #xB4DC :lv #xB4DD #xB4F7 :lvt
    #xB4F8 #xB4F8 :lv #xB4F9 #xB513 :lvt #xB514 #xB514 :lv #xB515 #xB52F :lvt
    #xB530 #xB530 :lv #xB531 #xB54B :lvt #xB54C #xB54C :lv #xB54D #xB567 :lvt
    #xB568 #xB568 :lv #xB569 #xB583 :lvt #xB584 #xB584 :lv #xB585 #xB59F :lvt
    #xB5A0 #xB5A0 :lv #xB5A1 #xB5BB :lvt #xB5BC #xB5BC :lv #xB5BD #xB5D7 :lvt
    #xB5D8 #xB5D8 :lv #xB5D9 #xB5F3 :lvt #xB5F4 #xB5F4 :lv #xB5F5 #xB60F :lvt
    #xB610 #xB610 :lv #xB611 #xB62B :lvt #xB62C #xB62C :lv #xB62D #xB647 :lvt
    #xB648 #xB648 :lv #xB649 #xB663 :lvt #xB664 #xB664 :lv #xB665 #xB67F :lvt
    #xB680 #xB680 :lv #xB681 #xB69B :lvt #xB69C #xB69C :lv #xB69D #xB6B7 :lvt
    #xB6B8 #xB6B8 :lv #xB6B9 #xB6D3 :lvt #xB6D4 #xB6D4 :lv #xB6D5 #xB6EF :lvt
    #xB6F0 #xB6F0 :lv #xB6F1 #xB70B :lvt #xB70C #xB70C :lv #xB70D #xB727 :lvt
    #xB728 #xB728 :lv #xB729 #xB743 :lvt #xB744 #xB744 :lv #xB745 #xB75F :lvt
    #xB760 #xB760 :lv #xB761 #xB77B :lvt #xB77C #xB77C :lv #xB77D #xB797 :lvt
    #xB798 #xB798 :lv #xB799 #xB7B3 :lvt #xB7B4 #xB7B4 :lv #xB7B5 #xB7CF :lvt
    #xB7D0 #xB7D0 :lv #xB7D1 #xB7EB :lvt #xB7EC #xB7EC :lv #xB7ED #xB807 :lvt
    #xB808 #xB808 :lv #xB809 #xB823 :lvt #xB824 #xB824 :lv #xB825 #xB83F :lvt
    #xB840 #xB840 :lv #xB841 #xB85B :lvt #xB85C #xB85C :lv #xB85D #xB877 :lvt
    #xB878 #xB878 :lv #xB879 #xB893 :lvt #xB894 #xB894 :lv #xB895 #xB8AF :lvt
    #xB8B0 #xB8B0 :lv #xB8B1 #xB8CB :lvt #xB8CC #xB8CC :lv #xB8CD #xB8E7 :lvt
    #xB8E8 #xB8E8 :lv #xB8E9 #xB903 :lvt #xB904 #xB904 :lv #xB905 #xB91F :lvt
    #xB920 #xB920 :lv #xB921 #xB93B :lvt #xB93C #xB93C :lv #xB93D #xB957 :lvt
    #xB958 #xB958 :lv #xB959 #xB973 :lvt #xB974 #xB974 :lv #xB975 #xB98F :lvt
    #xB990 #xB990 :lv #xB991 #xB9AB :lvt #xB9AC #xB9AC :lv #xB9AD #xB9C7 :lvt
    #xB9C8 #xB9C8 :lv #xB9C9 #xB9E3 :lvt #xB9E4 #xB9E4 :lv #xB9E5 #xB9FF :lvt
    #xBA00 #xBA00 :lv #xBA01 #xBA1B :lvt #xBA1C #xBA1C :lv #xBA1D #xBA37 :lvt
    #xBA38 #xBA38 :lv #xBA39 #xBA53 :lvt #xBA54 #xBA54 :lv #xBA55 #xBA6F :lvt
    #xBA70 #xBA70 :lv #xBA71 #xBA8B :lvt #xBA8C #xBA8C :lv #xBA8D #xBAA7 :lvt
    #xBAA8 #xBAA8 :lv #xBAA9 #xBAC3 :lvt #xBAC4 #xBAC4 :lv #xBAC5 #xBADF :lvt
    #xBAE0 #xBAE0 :lv #xBAE1 #xBAFB :lvt #xBAFC #xBAFC :lv #xBAFD #xBB17 :lvt
    #xBB18 #xBB18 :lv #xBB19 #xBB33 :lvt #xBB34 #xBB34 :lv #xBB35 #xBB4F :lvt
    #xBB50 #xBB50 :lv #xBB51 #xBB6B :lvt #xBB6C #xBB6C :lv #xBB6D #xBB87 :lvt
    #xBB88 #xBB88 :lv #xBB89 #xBBA3 :lvt #xBBA4 #xBBA4 :lv #xBBA5 #xBBBF :lvt
    #xBBC0 #xBBC0 :lv #xBBC1 #xBBDB :lvt #xBBDC #xBBDC :lv #xBBDD #xBBF7 :lvt
    #xBBF8 #xBBF8 :lv #xBBF9 #xBC13 :lvt #xBC14 #xBC14 :lv #xBC15 #xBC2F :lvt
    #xBC30 #xBC30 :lv #xBC31 #xBC4B :lvt #xBC4C #xBC4C :lv #xBC4D #xBC67 :lvt
    #xBC68 #xBC68 :lv #xBC69 #xBC83 :lvt #xBC84 #xBC84 :lv #xBC85 #xBC9F :lvt
    #xBCA0 #xBCA0 :lv #xBCA1 #xBCBB :lvt #xBCBC #xBCBC :lv #xBCBD #xBCD7 :lvt
    #xBCD8 #xBCD8 :lv #xBCD9 #xBCF3 :lvt #xBCF4 #xBCF4 :lv #xBCF5 #xBD0F :lvt
    #xBD10 #xBD10 :lv #xBD11 #xBD2B :lvt #xBD2C #xBD2C :lv #xBD2D #xBD47 :lvt
    #xBD48 #xBD48 :lv #xBD49 #xBD63 :lvt #xBD64 #xBD64 :lv #xBD65 #xBD7F :lvt
    #xBD80 #xBD80 :lv #xBD81 #xBD9B :lvt #xBD9C #xBD9C :lv #xBD9D #xBDB7 :lvt
    #xBDB8 #xBDB8 :lv #xBDB9 #xBDD3 :lvt #xBDD4 #xBDD4 :lv #xBDD5 #xBDEF :lvt
    #xBDF0 #xBDF0 :lv #xBDF1 #xBE0B :lvt #xBE0C #xBE0C :lv #xBE0D #xBE27 :lvt
    #xBE28 #xBE28 :lv #xBE29 #xBE43 :lvt #xBE44 #xBE44 :lv #xBE45 #xBE5F :lvt
    #xBE60 #xBE60 :lv #xBE61 #xBE7B :lvt #xBE7C #xBE7C :lv #xBE7D #xBE97 :lvt
    #xBE98 #xBE98 :lv #xBE99 #xBEB3 :lvt #xBEB4 #xBEB4 :lv #xBEB5 #xBECF :lvt
    #xBED0 #xBED0 :lv #xBED1 #xBEEB :lvt #xBEEC #xBEEC :lv #xBEED #xBF07 :lvt
    #xBF08 #xBF08 :lv #xBF09 #xBF23 :lvt #xBF24 #xBF24 :lv #xBF25 #xBF3F :lvt
    #xBF40 #xBF40 :lv #xBF41 #xBF5B :lvt #xBF5C #xBF5C :lv #xBF5D #xBF77 :lvt
    #xBF78 #xBF78 :lv #xBF79 #xBF93 :lvt #xBF94 #xBF94 :lv #xBF95 #xBFAF :lvt
    #xBFB0 #xBFB0 :lv #xBFB1 #xBFCB :lvt #xBFCC #xBFCC :lv #xBFCD #xBFE7 :lvt
    #xBFE8 #xBFE8 :lv #xBFE9 #xC003 :lvt #xC004 #xC004 :lv #xC005 #xC01F :lvt
    #xC020 #xC020 :lv #xC021 #xC03B :lvt #xC03C #xC03C :lv #xC03D #xC057 :lvt
    #xC058 #xC058 :lv #xC059 #xC073 :lvt #xC074 #xC074 :lv #xC075 #xC08F :lvt
    #xC090 #xC090 :lv #xC091 #xC0AB :lvt #xC0AC #xC0AC :lv #xC0AD #xC0C7 :lvt
    #xC0C8 #xC0C8 :lv #xC0C9 #xC0E3 :lvt #xC0E4 #xC0E4 :lv #xC0E5 #xC0FF :lvt
    #xC100 #xC100 :lv #xC101 #xC11B :lvt #xC11C #xC11C :lv #xC11D #xC137 :lvt
    #xC138 #xC138 :lv #xC139 #xC153 :lvt #xC154 #xC154 :lv #xC155 #xC16F :lvt
    #xC170 #xC170 :lv #xC171 #xC18B :lvt #xC18C #xC18C :lv #xC18D #xC1A7 :lvt
    #xC1A8 #xC1A8 :lv #xC1A9 #xC1C3 :lvt #xC1C4 #xC1C4 :lv #xC1C5 #xC1DF :lvt
    #xC1E0 #xC1E0 :lv #xC1E1 #xC1FB :lvt #xC1FC #xC1FC :lv #xC1FD #xC217 :lvt
    #xC218 #xC218 :lv #xC219 #xC233 :lvt #xC234 #xC234 :lv #xC235 #xC24F :lvt
    #xC250 #xC250 :lv #xC251 #xC26B :lvt #xC26C #xC26C :lv #xC26D #xC287 :lvt
    #xC288 #xC288 :lv #xC289 #xC2A3 :lvt #xC2A4 #xC2A4 :lv #xC2A5 #xC2BF :lvt
    #xC2C0 #xC2C0 :lv #xC2C1 #xC2DB :lvt #xC2DC #xC2DC :lv #xC2DD #xC2F7 :lvt
    #xC2F8 #xC2F8 :lv #xC2F9 #xC313 :lvt #xC314 #xC314 :lv #xC315 #xC32F :lvt
    #xC330 #xC330 :lv #xC331 #xC34B :lvt #xC34C #xC34C :lv #xC34D #xC367 :lvt
    #xC368 #xC368 :lv #xC369 #xC383 :lvt #xC384 #xC384 :lv #xC385 #xC39F :lvt
    #xC3A0 #xC3A0 :lv #xC3A1 #xC3BB :lvt #xC3BC #xC3BC :lv #xC3BD #xC3D7 :lvt
    #xC3D8 #xC3D8 :lv #xC3D9 #xC3F3 :lvt #xC3F4 #xC3F4 :lv #xC3F5 #xC40F :lvt
    #xC410 #xC410 :lv #xC411 #xC42B :lvt #xC42C #xC42C :lv #xC42D #xC447 :lvt
    #xC448 #xC448 :lv #xC449 #xC463 :lvt #xC464 #xC464 :lv #xC465 #xC47F :lvt
    #xC480 #xC480 :lv #xC481 #xC49B :lvt #xC49C #xC49C :lv #xC49D #xC4B7 :lvt
    #xC4B8 #xC4B8 :lv #xC4B9 #xC4D3 :lvt #xC4D4 #xC4D4 :lv #xC4D5 #xC4EF :lvt
    #xC4F0 #xC4F0 :lv #xC4F1 #xC50B :lvt #xC50C #xC50C :lv #xC50D #xC527 :lvt
    #xC528 #xC528 :lv #xC529 #xC543 :lvt #xC544 #xC544 :lv #xC545 #xC55F :lvt
    #xC560 #xC560 :lv #xC561 #xC57B :lvt #xC57C #xC57C :lv #xC57D #xC597 :lvt
    #xC598 #xC598 :lv #xC599 #xC5B3 :lvt #xC5B4 #xC5B4 :lv #xC5B5 #xC5CF :lvt
    #xC5D0 #xC5D0 :lv #xC5D1 #xC5EB :lvt #xC5EC #xC5EC :lv #xC5ED #xC607 :lvt
    #xC608 #xC608 :lv #xC609 #xC623 :lvt #xC624 #xC624 :lv #xC625 #xC63F :lvt
    #xC640 #xC640 :lv #xC641 #xC65B :lvt #xC65C #xC65C :lv #xC65D #xC677 :lvt
    #xC678 #xC678 :lv #xC679 #xC693 :lvt #xC694 #xC694 :lv #xC695 #xC6AF :lvt
    #xC6B0 #xC6B0 :lv #xC6B1 #xC6CB :lvt #xC6CC #xC6CC :lv #xC6CD #xC6E7 :lvt
    #xC6E8 #xC6E8 :lv #xC6E9 #xC703 :lvt #xC704 #xC704 :lv #xC705 #xC71F :lvt
    #xC720 #xC720 :lv #xC721 #xC73B :lvt #xC73C #xC73C :lv #xC73D #xC757 :lvt
    #xC758 #xC758 :lv #xC759 #xC773 :lvt #xC774 #xC774 :lv #xC775 #xC78F :lvt
    #xC790 #xC790 :lv #xC791 #xC7AB :lvt #xC7AC #xC7AC :lv #xC7AD #xC7C7 :lvt
    #xC7C8 #xC7C8 :lv #xC7C9 #xC7E3 :lvt #xC7E4 #xC7E4 :lv #xC7E5 #xC7FF :lvt
    #xC800 #xC800 :lv #xC801 #xC81B :lvt #xC81C #xC81C :lv #xC81D #xC837 :lvt
    #xC838 #xC838 :lv #xC839 #xC853 :lvt #xC854 #xC854 :lv #xC855 #xC86F :lvt
    #xC870 #xC870 :lv #xC871 #xC88B :lvt #xC88C #xC88C :lv #xC88D #xC8A7 :lvt
    #xC8A8 #xC8A8 :lv #xC8A9 #xC8C3 :lvt #xC8C4 #xC8C4 :lv #xC8C5 #xC8DF :lvt
    #xC8E0 #xC8E0 :lv #xC8E1 #xC8FB :lvt #xC8FC #xC8FC :lv #xC8FD #xC917 :lvt
    #xC918 #xC918 :lv #xC919 #xC933 :lvt #xC934 #xC934 :lv #xC935 #xC94F :lvt
    #xC950 #xC950 :lv #xC951 #xC96B :lvt #xC96C #xC96C :lv #xC96D #xC987 :lvt
    #xC988 #xC988 :lv #xC989 #xC9A3 :lvt #xC9A4 #xC9A4 :lv #xC9A5 #xC9BF :lvt
    #xC9C0 #xC9C0 :lv #xC9C1 #xC9DB :lvt #xC9DC #xC9DC :lv #xC9DD #xC9F7 :lvt
    #xC9F8 #xC9F8 :lv #xC9F9 #xCA13 :lvt #xCA14 #xCA14 :lv #xCA15 #xCA2F :lvt
    #xCA30 #xCA30 :lv #xCA31 #xCA4B :lvt #xCA4C #xCA4C :lv #xCA4D #xCA67 :lvt
    #xCA68 #xCA68 :lv #xCA69 #xCA83 :lvt #xCA84 #xCA84 :lv #xCA85 #xCA9F :lvt
    #xCAA0 #xCAA0 :lv #xCAA1 #xCABB :lvt #xCABC #xCABC :lv #xCABD #xCAD7 :lvt
    #xCAD8 #xCAD8 :lv #xCAD9 #xCAF3 :lvt #xCAF4 #xCAF4 :lv #xCAF5 #xCB0F :lvt
    #xCB10 #xCB10 :lv #xCB11 #xCB2B :lvt #xCB2C #xCB2C :lv #xCB2D #xCB47 :lvt
    #xCB48 #xCB48 :lv #xCB49 #xCB63 :lvt #xCB64 #xCB64 :lv #xCB65 #xCB7F :lvt
    #xCB80 #xCB80 :lv #xCB81 #xCB9B :lvt #xCB9C #xCB9C :lv #xCB9D #xCBB7 :lvt
    #xCBB8 #xCBB8 :lv #xCBB9 #xCBD3 :lvt #xCBD4 #xCBD4 :lv #xCBD5 #xCBEF :lvt
    #xCBF0 #xCBF0 :lv #xCBF1 #xCC0B :lvt #xCC0C #xCC0C :lv #xCC0D #xCC27 :lvt
    #xCC28 #xCC28 :lv #xCC29 #xCC43 :lvt #xCC44 #xCC44 :lv #xCC45 #xCC5F :lvt
    #xCC60 #xCC60 :lv #xCC61 #xCC7B :lvt #xCC7C #xCC7C :lv #xCC7D #xCC97 :lvt
    #xCC98 #xCC98 :lv #xCC99 #xCCB3 :lvt #xCCB4 #xCCB4 :lv #xCCB5 #xCCCF :lvt
    #xCCD0 #xCCD0 :lv #xCCD1 #xCCEB :lvt #xCCEC #xCCEC :lv #xCCED #xCD07 :lvt
    #xCD08 #xCD08 :lv #xCD09 #xCD23 :lvt #xCD24 #xCD24 :lv #xCD25 #xCD3F :lvt
    #xCD40 #xCD40 :lv #xCD41 #xCD5B :lvt #xCD5C #xCD5C :lv #xCD5D #xCD77 :lvt
    #xCD78 #xCD78 :lv #xCD79 #xCD93 :lvt #xCD94 #xCD94 :lv #xCD95 #xCDAF :lvt
    #xCDB0 #xCDB0 :lv #xCDB1 #xCDCB :lvt #xCDCC #xCDCC :lv #xCDCD #xCDE7 :lvt
    #xCDE8 #xCDE8 :lv #xCDE9 #xCE03 :lvt #xCE04 #xCE04 :lv #xCE05 #xCE1F :lvt
    #xCE20 #xCE20 :lv #xCE21 #xCE3B :lvt #xCE3C #xCE3C :lv #xCE3D #xCE57 :lvt
    #xCE58 #xCE58 :lv #xCE59 #xCE73 :lvt #xCE74 #xCE74 :lv #xCE75 #xCE8F :lvt
    #xCE90 #xCE90 :lv #xCE91 #xCEAB :lvt #xCEAC #xCEAC :lv #xCEAD #xCEC7 :lvt
    #xCEC8 #xCEC8 :lv #xCEC9 #xCEE3 :lvt #xCEE4 #xCEE4 :lv #xCEE5 #xCEFF :lvt
    #xCF00 #xCF00 :lv #xCF01 #xCF1B :lvt #xCF1C #xCF1C :lv #xCF1D #xCF37 :lvt
    #xCF38 #xCF38 :lv #xCF39 #xCF53 :lvt #xCF54 #xCF54 :lv #xCF55 #xCF6F :lvt
    #xCF70 #xCF70 :lv #xCF71 #xCF8B :lvt #xCF8C #xCF8C :lv #xCF8D #xCFA7 :lvt
    #xCFA8 #xCFA8 :lv #xCFA9 #xCFC3 :lvt #xCFC4 #xCFC4 :lv #xCFC5 #xCFDF :lvt
    #xCFE0 #xCFE0 :lv #xCFE1 #xCFFB :lvt #xCFFC #xCFFC :lv #xCFFD #xD017 :lvt
    #xD018 #xD018 :lv #xD019 #xD033 :lvt #xD034 #xD034 :lv #xD035 #xD04F :lvt
    #xD050 #xD050 :lv #xD051 #xD06B :lvt #xD06C #xD06C :lv #xD06D #xD087 :lvt
    #xD088 #xD088 :lv #xD089 #xD0A3 :lvt #xD0A4 #xD0A4 :lv #xD0A5 #xD0BF :lvt
    #xD0C0 #xD0C0 :lv #xD0C1 #xD0DB :lvt #xD0DC #xD0DC :lv #xD0DD #xD0F7 :lvt
    #xD0F8 #xD0F8 :lv #xD0F9 #xD113 :lvt #xD114 #xD114 :lv #xD115 #xD12F :lvt
    #xD130 #xD130 :lv #xD131 #xD14B :lvt #xD14C #xD14C :lv #xD14D #xD167 :lvt
    #xD168 #xD168 :lv #xD169 #xD183 :lvt #xD184 #xD184 :lv #xD185 #xD19F :lvt
    #xD1A0 #xD1A0 :lv #xD1A1 #xD1BB :lvt #xD1BC #xD1BC :lv #xD1BD #xD1D7 :lvt
    #xD1D8 #xD1D8 :lv #xD1D9 #xD1F3 :lvt #xD1F4 #xD1F4 :lv #xD1F5 #xD20F :lvt
    #xD210 #xD210 :lv #xD211 #xD22B :lvt #xD22C #xD22C :lv #xD22D #xD247 :lvt
    #xD248 #xD248 :lv #xD249 #xD263 :lvt #xD264 #xD264 :lv #xD265 #xD27F :lvt
    #xD280 #xD280 :lv #xD281 #xD29B :lvt #xD29C #xD29C :lv #xD29D #xD2B7 :lvt
    #xD2B8 #xD2B8 :lv #xD2B9 #xD2D3 :lvt #xD2D4 #xD2D4 :lv #xD2D5 #xD2EF :lvt
    #xD2F0 #xD2F0 :lv #xD2F1 #xD30B :lvt #xD30C #xD30C :lv #xD30D #xD327 :lvt
    #xD328 #xD328 :lv #xD329 #xD343 :lvt #xD344 #xD344 :lv #xD345 #xD35F :lvt
    #xD360 #xD360 :lv #xD361 #xD37B :lvt #xD37C #xD37C :lv #xD37D #xD397 :lvt
    #xD398 #xD398 :lv #xD399 #xD3B3 :lvt #xD3B4 #xD3B4 :lv #xD3B5 #xD3CF :lvt
    #xD3D0 #xD3D0 :lv #xD3D1 #xD3EB :lvt #xD3EC #xD3EC :lv #xD3ED #xD407 :lvt
    #xD408 #xD408 :lv #xD409 #xD423 :lvt #xD424 #xD424 :lv #xD425 #xD43F :lvt
    #xD440 #xD440 :lv #xD441 #xD45B :lvt #xD45C #xD45C :lv #xD45D #xD477 :lvt
    #xD478 #xD478 :lv #xD479 #xD493 :lvt #xD494 #xD494 :lv #xD495 #xD4AF :lvt
    #xD4B0 #xD4B0 :lv #xD4B1 #xD4CB :lvt #xD4CC #xD4CC :lv #xD4CD #xD4E7 :lvt
    #xD4E8 #xD4E8 :lv #xD4E9 #xD503 :lvt #xD504 #xD504 :lv #xD505 #xD51F :lvt
    #xD520 #xD520 :lv #xD521 #xD53B :lvt #xD53C #xD53C :lv #xD53D #xD557 :lvt
    #xD558 #xD558 :lv #xD559 #xD573 :lvt #xD574 #xD574 :lv #xD575 #xD58F :lvt
    #xD590 #xD590 :lv #xD591 #xD5AB :lvt #xD5AC #xD5AC :lv #xD5AD #xD5C7 :lvt
    #xD5C8 #xD5C8 :lv #xD5C9 #xD5E3 :lvt #xD5E4 #xD5E4 :lv #xD5E5 #xD5FF :lvt
    #xD600 #xD600 :lv #xD601 #xD61B :lvt #xD61C #xD61C :lv #xD61D #xD637 :lvt
    #xD638 #xD638 :lv #xD639 #xD653 :lvt #xD654 #xD654 :lv #xD655 #xD66F :lvt
    #xD670 #xD670 :lv #xD671 #xD68B :lvt #xD68C #xD68C :lv #xD68D #xD6A7 :lvt
    #xD6A8 #xD6A8 :lv #xD6A9 #xD6C3 :lvt #xD6C4 #xD6C4 :lv #xD6C5 #xD6DF :lvt
    #xD6E0 #xD6E0 :lv #xD6E1 #xD6FB :lvt #xD6FC #xD6FC :lv #xD6FD #xD717 :lvt
    #xD718 #xD718 :lv #xD719 #xD733 :lvt #xD734 #xD734 :lv #xD735 #xD74F :lvt
    #xD750 #xD750 :lv #xD751 #xD76B :lvt #xD76C #xD76C :lv #xD76D #xD787 :lvt
    #xD788 #xD788 :lv #xD789 #xD7A3 :lvt #xD7B0 #xD7C6 :v #xD7CB #xD7FB :t
    #xFB1E #xFB1E :extend #xFE00 #xFE0F :extend #xFE20 #xFE2F :extend #xFEFF #xFEFF :control
    #xFF9E #xFF9F :extend #xFFF0 #xFFFB :control #x101FD #x101FD :extend #x102E0 #x102E0 :extend
    #x10376 #x1037A :extend #x10A01 #x10A03 :extend #x10A05 #x10A06 :extend #x10A0C #x10A0F :extend
    #x10A38 #x10A3A :extend #x10A3F #x10A3F :extend #x10AE5 #x10AE6 :extend #x10D24 #x10D27 :extend
    #x10EAB #x10EAC :extend #x10EFD #x10EFF :extend #x10F46 #x10F50 :extend #x10F82 #x10F85 :extend
    #x11000 #x11000 :spacingmark #x11001 #x11001 :extend #x11002 #x11002 :spacingmark #x11038 #x11046 :extend
    #x11070 #x11070 :extend #x11073 #x11074 :extend #x1107F #x11081 :extend #x11082 #x11082 :spacingmark
    #x110B0 #x110B2 :spacingmark #x110B3 #x110B6 :extend #x110B7 #x110B8 :spacingmark #x110B9 #x110BA :extend
    #x110BD #x110BD :prepend #x110C2 #x110C2 :extend #x110CD #x110CD :prepend #x11100 #x11102 :extend
    #x11127 #x1112B :extend #x1112C #x1112C :spacingmark #x1112D #x11134 :extend #x11145 #x11146 :spacingmark
    #x11173 #x11173 :extend #x11180 #x11181 :extend #x11182 #x11182 :spacingmark #x111B3 #x111B5 :spacingmark
    #x111B6 #x111BE :extend #x111BF #x111C0 :spacingmark #x111C2 #x111C3 :prepend #x111C9 #x111CC :extend
    #x111CE #x111CE :spacingmark #x111CF #x111CF :extend #x1122C #x1122E :spacingmark #x1122F #x11231 :extend
    #x11232 #x11233 :spacingmark #x11234 #x11234 :extend #x11235 #x11235 :spacingmark #x11236 #x11237 :extend
    #x1123E #x1123E :extend #x11241 #x11241 :extend #x112DF #x112DF :extend #x112E0 #x112E2 :spacingmark
    #x112E3 #x112EA :extend #x11300 #x11301 :extend #x11302 #x11303 :spacingmark #x1133B #x1133C :extend
    #x1133E #x1133E :extend #x1133F #x1133F :spacingmark #x11340 #x11340 :extend #x11341 #x11344 :spacingmark
    #x11347 #x11348 :spacingmark #x1134B #x1134D :spacingmark #x11357 #x11357 :extend #x11362 #x11363 :spacingmark
    #x11366 #x1136C :extend #x11370 #x11374 :extend #x11435 #x11437 :spacingmark #x11438 #x1143F :extend
    #x11440 #x11441 :spacingmark #x11442 #x11444 :extend #x11445 #x11445 :spacingmark #x11446 #x11446 :extend
    #x1145E #x1145E :extend #x114B0 #x114B0 :extend #x114B1 #x114B2 :spacingmark #x114B3 #x114B8 :extend
    #x114B9 #x114B9 :spacingmark #x114BA #x114BA :extend #x114BB #x114BC :spacingmark #x114BD #x114BD :extend
    #x114BE #x114BE :spacingmark #x114BF #x114C0 :extend #x114C1 #x114C1 :spacingmark #x114C2 #x114C3 :extend
    #x115AF #x115AF :extend #x115B0 #x115B1 :spacingmark #x115B2 #x115B5 :extend #x115B8 #x115BB :spacingmark
    #x115BC #x115BD :extend #x115BE #x115BE :spacingmark #x115BF #x115C0 :extend #x115DC #x115DD :extend
    #x11630 #x11632 :spacingmark #x11633 #x1163A :extend #x1163B #x1163C :spacingmark #x1163D #x1163D :extend
    #x1163E #x1163E :spacingmark #x1163F #x11640 :extend #x116AB #x116AB :extend #x116AC #x116AC :spacingmark
    #x116AD #x116AD :extend #x116AE #x116AF :spacingmark #x116B0 #x116B5 :extend #x116B6 #x116B6 :spacingmark
    #x116B7 #x116B7 :extend #x1171D #x1171F :extend #x11722 #x11725 :extend #x11726 #x11726 :spacingmark
    #x11727 #x1172B :extend #x1182C #x1182E :spacingmark #x1182F #x11837 :extend #x11838 #x11838 :spacingmark
    #x11839 #x1183A :extend #x11930 #x11930 :extend #x11931 #x11935 :spacingmark #x11937 #x11938 :spacingmark
    #x1193B #x1193C :extend #x1193D #x1193D :spacingmark #x1193E #x1193E :extend #x1193F #x1193F :prepend
    #x11940 #x11940 :spacingmark #x11941 #x11941 :prepend #x11942 #x11942 :spacingmark #x11943 #x11943 :extend
    #x119D1 #x119D3 :spacingmark #x119D4 #x119D7 :extend #x119DA #x119DB :extend #x119DC #x119DF :spacingmark
    #x119E0 #x119E0 :extend #x119E4 #x119E4 :spacingmark #x11A01 #x11A0A :extend #x11A33 #x11A38 :extend
    #x11A39 #x11A39 :spacingmark #x11A3A #x11A3A :prepend #x11A3B #x11A3E :extend #x11A47 #x11A47 :extend
    #x11A51 #x11A56 :extend #x11A57 #x11A58 :spacingmark #x11A59 #x11A5B :extend #x11A84 #x11A89 :prepend
    #x11A8A #x11A96 :extend #x11A97 #x11A97 :spacingmark #x11A98 #x11A99 :extend #x11C2F #x11C2F :spacingmark
    #x11C30 #x11C36 :extend #x11C38 #x11C3D :extend #x11C3E #x11C3E :spacingmark #x11C3F #x11C3F :extend
    #x11C92 #x11CA7 :extend #x11CA9 #x11CA9 :spacingmark #x11CAA #x11CB0 :extend #x11CB1 #x11CB1 :spacingmark
    #x11CB2 #x11CB3 :extend #x11CB4 #x11CB4 :spacingmark #x11CB5 #x11CB6 :extend #x11D31 #x11D36 :extend
    #x11D3A #x11D3A :extend #x11D3C #x11D3D :extend #x11D3F #x11D45 :extend #x11D46 #x11D46 :prepend
    #x11D47 #x11D47 :extend #x11D8A #x11D8E :spacingmark #x11D90 #x11D91 :extend #x11D93 #x11D94 :spacingmark
    #x11D95 #x11D95 :extend #x11D96 #x11D96 :spacingmark #x11D97 #x11D97 :extend #x11EF3 #x11EF4 :extend
    #x11EF5 #x11EF6 :spacingmark #x11F00 #x11F01 :extend #x11F02 #x11F02 :prepend #x11F03 #x11F03 :spacingmark
    #x11F34 #x11F35 :spacingmark #x11F36 #x11F3A :extend #x11F3E #x11F3F :spacingmark #x11F40 #x11F40 :extend
    #x11F41 #x11F41 :spacingmark #x11F42 #x11F42 :extend #x13430 #x1343F :control #x13440 #x13440 :extend
    #x13447 #x13455 :extend #x16AF0 #x16AF4 :extend #x16B30 #x16B36 :extend #x16F4F #x16F4F :extend
    #x16F51 #x16F87 :spacingmark #x16F8F #x16F92 :extend #x16FE4 #x16FE4 :extend #x16FF0 #x16FF1 :spacingmark
    #x1BC9D #x1BC9E :extend #x1BCA0 #x1BCA3 :control #x1CF00 #x1CF2D :extend #x1CF30 #x1CF46 :extend
    #x1D165 #x1D165 :extend #x1D166 #x1D166 :spacingmark #x1D167 #x1D169 :extend #x1D16D #x1D16D :spacingmark
    #x1D16E #x1D172 :extend #x1D173 #x1D17A :control #x1D17B #x1D182 :extend #x1D185 #x1D18B :extend
    #x1D1AA #x1D1AD :extend #x1D242 #x1D244 :extend #x1DA00 #x1DA36 :extend #x1DA3B #x1DA6C :extend
    #x1DA75 #x1DA75 :extend #x1DA84 #x1DA84 :extend #x1DA9B #x1DA9F :extend #x1DAA1 #x1DAAF :extend
    #x1E000 #x1E006 :extend #x1E008 #x1E018 :extend #x1E01B #x1E021 :extend #x1E023 #x1E024 :extend
    #x1E026 #x1E02A :extend #x1E08F #x1E08F :extend #x1E130 #x1E136 :extend #x1E2AE #x1E2AE :extend
    #x1E2EC #x1E2EF :extend #x1E4EC #x1E4EF :extend #x1E8D0 #x1E8D6 :extend #x1E944 #x1E94A :extend
    #x1F1E6 #x1F1FF :regional-indicator #x1F3FB #x1F3FF :extend #xE0000 #xE001F :control #xE0020 #xE007F :extend
    #xE0080 #xE00FF :control #xE0100 #xE01EF :extend #xE01F0 #xE0FFF :control)
  "Unicode 15.1.0 Grapheme_Cluster_Break: START END CLASS, every codepoint
   in no range being Other.")

(defparameter +extended-pictographic-ranges+
  #(#xA9 #xA9 #xAE #xAE #x203C #x203C #x2049 #x2049
    #x2122 #x2122 #x2139 #x2139 #x2194 #x2199 #x21A9 #x21AA
    #x231A #x231B #x2328 #x2328 #x2388 #x2388 #x23CF #x23CF
    #x23E9 #x23F3 #x23F8 #x23FA #x24C2 #x24C2 #x25AA #x25AB
    #x25B6 #x25B6 #x25C0 #x25C0 #x25FB #x25FE #x2600 #x2605
    #x2607 #x2612 #x2614 #x2685 #x2690 #x2705 #x2708 #x2712
    #x2714 #x2714 #x2716 #x2716 #x271D #x271D #x2721 #x2721
    #x2728 #x2728 #x2733 #x2734 #x2744 #x2744 #x2747 #x2747
    #x274C #x274C #x274E #x274E #x2753 #x2755 #x2757 #x2757
    #x2763 #x2767 #x2795 #x2797 #x27A1 #x27A1 #x27B0 #x27B0
    #x27BF #x27BF #x2934 #x2935 #x2B05 #x2B07 #x2B1B #x2B1C
    #x2B50 #x2B50 #x2B55 #x2B55 #x3030 #x3030 #x303D #x303D
    #x3297 #x3297 #x3299 #x3299 #x1F000 #x1F0FF #x1F10D #x1F10F
    #x1F12F #x1F12F #x1F16C #x1F171 #x1F17E #x1F17F #x1F18E #x1F18E
    #x1F191 #x1F19A #x1F1AD #x1F1E5 #x1F201 #x1F20F #x1F21A #x1F21A
    #x1F22F #x1F22F #x1F232 #x1F23A #x1F23C #x1F23F #x1F249 #x1F3FA
    #x1F400 #x1F53D #x1F546 #x1F64F #x1F680 #x1F6FF #x1F774 #x1F77F
    #x1F7D5 #x1F7FF #x1F80C #x1F80F #x1F848 #x1F84F #x1F85A #x1F85F
    #x1F888 #x1F88F #x1F8AE #x1F8FF #x1F90C #x1F93A #x1F93C #x1F945
    #x1F947 #x1FAFF #x1FC00 #x1FFFD)
  "Unicode 15.1.0 Extended_Pictographic: START END pairs.")

(defparameter +indic-conjunct-break-ranges+
  #(#x300 #x34E :extend #x350 #x36F :extend #x483 #x487 :extend #x591 #x5BD :extend
    #x5BF #x5BF :extend #x5C1 #x5C2 :extend #x5C4 #x5C5 :extend #x5C7 #x5C7 :extend
    #x610 #x61A :extend #x64B #x65F :extend #x670 #x670 :extend #x6D6 #x6DC :extend
    #x6DF #x6E4 :extend #x6E7 #x6E8 :extend #x6EA #x6ED :extend #x711 #x711 :extend
    #x730 #x74A :extend #x7EB #x7F3 :extend #x7FD #x7FD :extend #x816 #x819 :extend
    #x81B #x823 :extend #x825 #x827 :extend #x829 #x82D :extend #x859 #x85B :extend
    #x898 #x89F :extend #x8CA #x8E1 :extend #x8E3 #x8FF :extend #x915 #x939 :consonant
    #x93C #x93C :extend #x94D #x94D :linker #x951 #x954 :extend #x958 #x95F :consonant
    #x978 #x97F :consonant #x995 #x9A8 :consonant #x9AA #x9B0 :consonant #x9B2 #x9B2 :consonant
    #x9B6 #x9B9 :consonant #x9BC #x9BC :extend #x9CD #x9CD :linker #x9DC #x9DD :consonant
    #x9DF #x9DF :consonant #x9F0 #x9F1 :consonant #x9FE #x9FE :extend #xA3C #xA3C :extend
    #xA95 #xAA8 :consonant #xAAA #xAB0 :consonant #xAB2 #xAB3 :consonant #xAB5 #xAB9 :consonant
    #xABC #xABC :extend #xACD #xACD :linker #xAF9 #xAF9 :consonant #xB15 #xB28 :consonant
    #xB2A #xB30 :consonant #xB32 #xB33 :consonant #xB35 #xB39 :consonant #xB3C #xB3C :extend
    #xB4D #xB4D :linker #xB5C #xB5D :consonant #xB5F #xB5F :consonant #xB71 #xB71 :consonant
    #xC15 #xC28 :consonant #xC2A #xC39 :consonant #xC3C #xC3C :extend #xC4D #xC4D :linker
    #xC55 #xC56 :extend #xC58 #xC5A :consonant #xCBC #xCBC :extend #xD15 #xD3A :consonant
    #xD3B #xD3C :extend #xD4D #xD4D :linker #xE38 #xE3A :extend #xE48 #xE4B :extend
    #xEB8 #xEBA :extend #xEC8 #xECB :extend #xF18 #xF19 :extend #xF35 #xF35 :extend
    #xF37 #xF37 :extend #xF39 #xF39 :extend #xF71 #xF72 :extend #xF74 #xF74 :extend
    #xF7A #xF7D :extend #xF80 #xF80 :extend #xF82 #xF84 :extend #xF86 #xF87 :extend
    #xFC6 #xFC6 :extend #x1037 #x1037 :extend #x1039 #x103A :extend #x108D #x108D :extend
    #x135D #x135F :extend #x1714 #x1714 :extend #x17D2 #x17D2 :extend #x17DD #x17DD :extend
    #x18A9 #x18A9 :extend #x1939 #x193B :extend #x1A17 #x1A18 :extend #x1A60 #x1A60 :extend
    #x1A75 #x1A7C :extend #x1A7F #x1A7F :extend #x1AB0 #x1ABD :extend #x1ABF #x1ACE :extend
    #x1B34 #x1B34 :extend #x1B6B #x1B73 :extend #x1BAB #x1BAB :extend #x1BE6 #x1BE6 :extend
    #x1C37 #x1C37 :extend #x1CD0 #x1CD2 :extend #x1CD4 #x1CE0 :extend #x1CE2 #x1CE8 :extend
    #x1CED #x1CED :extend #x1CF4 #x1CF4 :extend #x1CF8 #x1CF9 :extend #x1DC0 #x1DFF :extend
    #x200D #x200D :extend #x20D0 #x20DC :extend #x20E1 #x20E1 :extend #x20E5 #x20F0 :extend
    #x2CEF #x2CF1 :extend #x2D7F #x2D7F :extend #x2DE0 #x2DFF :extend #x302A #x302F :extend
    #x3099 #x309A :extend #xA66F #xA66F :extend #xA674 #xA67D :extend #xA69E #xA69F :extend
    #xA6F0 #xA6F1 :extend #xA82C #xA82C :extend #xA8E0 #xA8F1 :extend #xA92B #xA92D :extend
    #xA9B3 #xA9B3 :extend #xAAB0 #xAAB0 :extend #xAAB2 #xAAB4 :extend #xAAB7 #xAAB8 :extend
    #xAABE #xAABF :extend #xAAC1 #xAAC1 :extend #xAAF6 #xAAF6 :extend #xABED #xABED :extend
    #xFB1E #xFB1E :extend #xFE20 #xFE2F :extend #x101FD #x101FD :extend #x102E0 #x102E0 :extend
    #x10376 #x1037A :extend #x10A0D #x10A0D :extend #x10A0F #x10A0F :extend #x10A38 #x10A3A :extend
    #x10A3F #x10A3F :extend #x10AE5 #x10AE6 :extend #x10D24 #x10D27 :extend #x10EAB #x10EAC :extend
    #x10EFD #x10EFF :extend #x10F46 #x10F50 :extend #x10F82 #x10F85 :extend #x11070 #x11070 :extend
    #x1107F #x1107F :extend #x110BA #x110BA :extend #x11100 #x11102 :extend #x11133 #x11134 :extend
    #x11173 #x11173 :extend #x111CA #x111CA :extend #x11236 #x11236 :extend #x112E9 #x112EA :extend
    #x1133B #x1133C :extend #x11366 #x1136C :extend #x11370 #x11374 :extend #x11446 #x11446 :extend
    #x1145E #x1145E :extend #x114C3 #x114C3 :extend #x115C0 #x115C0 :extend #x116B7 #x116B7 :extend
    #x1172B #x1172B :extend #x1183A #x1183A :extend #x1193E #x1193E :extend #x11943 #x11943 :extend
    #x11A34 #x11A34 :extend #x11A47 #x11A47 :extend #x11A99 #x11A99 :extend #x11D42 #x11D42 :extend
    #x11D44 #x11D45 :extend #x11D97 #x11D97 :extend #x11F42 #x11F42 :extend #x16AF0 #x16AF4 :extend
    #x16B30 #x16B36 :extend #x1BC9E #x1BC9E :extend #x1D165 #x1D165 :extend #x1D167 #x1D169 :extend
    #x1D16E #x1D172 :extend #x1D17B #x1D182 :extend #x1D185 #x1D18B :extend #x1D1AA #x1D1AD :extend
    #x1D242 #x1D244 :extend #x1E000 #x1E006 :extend #x1E008 #x1E018 :extend #x1E01B #x1E021 :extend
    #x1E023 #x1E024 :extend #x1E026 #x1E02A :extend #x1E08F #x1E08F :extend #x1E130 #x1E136 :extend
    #x1E2AE #x1E2AE :extend #x1E2EC #x1E2EF :extend #x1E4EC #x1E4EF :extend #x1E8D0 #x1E8D6 :extend
    #x1E944 #x1E94A :extend)
  "Unicode 15.1.0 Indic_Conjunct_Break: START END CLASS (:consonant,
   :extend or :linker), every codepoint in no range being None.")
