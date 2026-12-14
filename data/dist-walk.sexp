;;;; data/dist-walk.sexp — the third-party part of the index Quicklisp's client
;;;; walks (internal record of 2026-12-02): what tools/dist-readiness.lisp's walk cells read.
;;;; Written by MAKE-WALK-DATA there, from the systems.txt of the dists named.
(:dists (("the seven repositories' .asd files" "2026-12-02") ("ultralisp" "20261202052000") ("quicklisp" "2026-11-29"))
 :found ("asdf" "uiop")
 :systems
 (("alexandria" "asdf")
  ("babel" "trivial-features" "alexandria")
  ("bordeaux-threads" "alexandria" "global-vars" "trivial-features"
   "trivial-garbage")
  ("cffi" "alexandria" "asdf" "babel" "trivial-features")
  ("cffi-grovel" "alexandria" "asdf" "cffi" "cffi-toolchain" "uiop")
  ("cffi-toolchain" "asdf" "cffi")
  ("cl-fad" "bordeaux-threads" "alexandria")
  ("cl-html5-parser" "asdf" "cl-ppcre" "flexi-streams" "string-case")
  ("cl-ppcre")
  ("cl-ppcre-unicode" "cl-ppcre" "cl-unicode")
  ("cl-unicode" "cl-unicode/base")
  ("cl-unicode/base" "cl-ppcre")
  ("cl-utilities")
  ("cl-xml-xmlns" "fxml" "fxml/xpath" "named-readtables" "alexandria"
   "trivial-package-local-nicknames")
  ("cl-xmlns-mathml" "cl-xml-xmlns")
  ("cl-xmlns-svg" "cl-xml-xmlns" "cl-xmlns-xlink")
  ("cl-xmlns-xhtml5" "cl-xml-xmlns")
  ("cl-xmlns-xlink" "cl-xml-xmlns")
  ("clack" "lack" "lack-middleware-backtrace" "lack-util" "bordeaux-threads"
   "usocket" "alexandria" "uiop")
  ("closer-mop")
  ("closure-common" "trivial-gray-streams" "babel")
  ("cxml" "cxml/dom" "cxml/klacks")
  ("cxml-stp" "cxml" "alexandria" "xpath")
  ("cxml/dom" "cxml/xml")
  ("cxml/klacks" "cxml/xml")
  ("cxml/xml" "closure-common" "puri" "trivial-gray-streams")
  ("damn-fast-stable-priority-queue" "alexandria" "asdf")
  ("flexi-streams" "trivial-gray-streams")
  ("fxml" "fxml/dom" "fxml/klacks")
  ("fxml/dom" "fxml/xml")
  ("fxml/klacks" "fxml/xml")
  ("fxml/runes" "babel" "named-readtables" "serapeum" "trivial-gray-streams")
  ("fxml/stp" "fxml" "alexandria" "xpath")
  ("fxml/xml" "fxml/runes" "quri" "flexi-streams" "alexandria" "serapeum"
   "split-sequence")
  ("fxml/xpath" "fxml/stp" "xpath")
  ("global-vars")
  ("heddle")
  ("heddle/ppcre" "cl-ppcre" "cl-ppcre-unicode" "heddle/xpath")
  ("heddle/xpath" "cl-unicode" "heddle")
  ("idna" "split-sequence")
  ("introspect-environment")
  ("iolib" "iolib.asdf" "iolib.conf" "iolib.base" "iolib/multiplex"
   "iolib/streams" "iolib/sockets")
  ("iolib.asdf" "alexandria")
  ("iolib.base" "iolib.asdf" "iolib.conf" "iolib.common-lisp" "alexandria"
   "split-sequence")
  ("iolib.common-lisp" "iolib.asdf" "iolib.conf" "alexandria")
  ("iolib.conf" "iolib.asdf")
  ("iolib/multiplex" "iolib.asdf" "iolib.conf" "iolib.base" "iolib/syscalls"
   "cffi")
  ("iolib/sockets" "iolib.asdf" "iolib.conf" "cffi-grovel" "iolib.base"
   "iolib/syscalls" "iolib/streams" "babel" "cffi" "bordeaux-threads" "idna"
   "swap-bytes")
  ("iolib/streams" "iolib.asdf" "iolib.conf" "iolib.base" "iolib/multiplex"
   "cffi")
  ("iolib/syscalls" "iolib.asdf" "iolib.conf" "cffi-grovel" "trivial-features"
   "cffi" "iolib.base")
  ("ironclad" "ironclad/core" "ironclad/ciphers" "ironclad/digests"
   "ironclad/macs" "ironclad/prngs" "ironclad/aeads" "ironclad/kdfs"
   "ironclad/public-keys")
  ("ironclad/aead/eax" "ironclad/core" "ironclad/mac/cmac")
  ("ironclad/aead/etm" "ironclad/core")
  ("ironclad/aead/gcm" "ironclad/core" "ironclad/mac/gmac")
  ("ironclad/aeads" "ironclad/core" "ironclad/aead/eax" "ironclad/aead/etm"
   "ironclad/aead/gcm")
  ("ironclad/cipher/aes" "ironclad/core")
  ("ironclad/cipher/arcfour" "ironclad/core")
  ("ironclad/cipher/aria" "ironclad/core")
  ("ironclad/cipher/blowfish" "ironclad/core")
  ("ironclad/cipher/camellia" "ironclad/core")
  ("ironclad/cipher/cast5" "ironclad/core")
  ("ironclad/cipher/chacha" "ironclad/core")
  ("ironclad/cipher/des" "ironclad/core")
  ("ironclad/cipher/idea" "ironclad/core")
  ("ironclad/cipher/kalyna" "ironclad/core")
  ("ironclad/cipher/keystream" "ironclad/core" "ironclad/cipher/chacha"
   "ironclad/cipher/salsa20")
  ("ironclad/cipher/kuznyechik" "ironclad/core")
  ("ironclad/cipher/misty1" "ironclad/core")
  ("ironclad/cipher/rc2" "ironclad/core")
  ("ironclad/cipher/rc5" "ironclad/core")
  ("ironclad/cipher/rc6" "ironclad/core")
  ("ironclad/cipher/salsa20" "ironclad/core")
  ("ironclad/cipher/seed" "ironclad/core")
  ("ironclad/cipher/serpent" "ironclad/core")
  ("ironclad/cipher/sm4" "ironclad/core")
  ("ironclad/cipher/sosemanuk" "ironclad/core")
  ("ironclad/cipher/square" "ironclad/core")
  ("ironclad/cipher/tea" "ironclad/core")
  ("ironclad/cipher/threefish" "ironclad/core")
  ("ironclad/cipher/twofish" "ironclad/core")
  ("ironclad/cipher/xchacha" "ironclad/core" "ironclad/cipher/chacha")
  ("ironclad/cipher/xor" "ironclad/core")
  ("ironclad/cipher/xsalsa20" "ironclad/core" "ironclad/cipher/salsa20")
  ("ironclad/cipher/xtea" "ironclad/core")
  ("ironclad/ciphers" "ironclad/core" "ironclad/cipher/aes"
   "ironclad/cipher/arcfour" "ironclad/cipher/aria" "ironclad/cipher/blowfish"
   "ironclad/cipher/camellia" "ironclad/cipher/cast5" "ironclad/cipher/chacha"
   "ironclad/cipher/xchacha" "ironclad/cipher/des" "ironclad/cipher/idea"
   "ironclad/cipher/kalyna" "ironclad/cipher/keystream"
   "ironclad/cipher/kuznyechik" "ironclad/cipher/misty1" "ironclad/cipher/rc2"
   "ironclad/cipher/rc5" "ironclad/cipher/rc6" "ironclad/cipher/salsa20"
   "ironclad/cipher/xsalsa20" "ironclad/cipher/seed" "ironclad/cipher/serpent"
   "ironclad/cipher/sm4" "ironclad/cipher/sosemanuk" "ironclad/cipher/square"
   "ironclad/cipher/tea" "ironclad/cipher/threefish" "ironclad/cipher/twofish"
   "ironclad/cipher/xor" "ironclad/cipher/xtea")
  ("ironclad/core" "bordeaux-threads")
  ("ironclad/digest/adler32" "ironclad/core")
  ("ironclad/digest/blake2" "ironclad/core")
  ("ironclad/digest/blake2s" "ironclad/core")
  ("ironclad/digest/crc24" "ironclad/core")
  ("ironclad/digest/crc32" "ironclad/core")
  ("ironclad/digest/groestl" "ironclad/core")
  ("ironclad/digest/jh" "ironclad/core")
  ("ironclad/digest/kupyna" "ironclad/core" "ironclad/cipher/kalyna")
  ("ironclad/digest/md2" "ironclad/core")
  ("ironclad/digest/md4" "ironclad/core")
  ("ironclad/digest/md5" "ironclad/core")
  ("ironclad/digest/ripemd-128" "ironclad/core")
  ("ironclad/digest/ripemd-160" "ironclad/core")
  ("ironclad/digest/sha1" "ironclad/core")
  ("ironclad/digest/sha256" "ironclad/core")
  ("ironclad/digest/sha3" "ironclad/core")
  ("ironclad/digest/sha512" "ironclad/core")
  ("ironclad/digest/skein" "ironclad/core" "ironclad/cipher/threefish")
  ("ironclad/digest/sm3" "ironclad/core")
  ("ironclad/digest/streebog" "ironclad/core")
  ("ironclad/digest/tiger" "ironclad/core")
  ("ironclad/digest/tree-hash" "ironclad/core" "ironclad/digest/tiger")
  ("ironclad/digest/whirlpool" "ironclad/core")
  ("ironclad/digests" "ironclad/core" "ironclad/digest/adler32"
   "ironclad/digest/blake2" "ironclad/digest/blake2s" "ironclad/digest/crc24"
   "ironclad/digest/crc32" "ironclad/digest/groestl" "ironclad/digest/jh"
   "ironclad/digest/kupyna" "ironclad/digest/md2" "ironclad/digest/md4"
   "ironclad/digest/md5" "ironclad/digest/ripemd-128"
   "ironclad/digest/ripemd-160" "ironclad/digest/sha1" "ironclad/digest/sha256"
   "ironclad/digest/sha3" "ironclad/digest/sha512" "ironclad/digest/skein"
   "ironclad/digest/sm3" "ironclad/digest/streebog" "ironclad/digest/tiger"
   "ironclad/digest/tree-hash" "ironclad/digest/whirlpool")
  ("ironclad/kdf/argon2" "ironclad/core" "ironclad/mac/blake2-mac")
  ("ironclad/kdf/bcrypt" "ironclad/core" "ironclad/cipher/blowfish"
   "ironclad/digest/sha512")
  ("ironclad/kdf/hmac" "ironclad/core" "ironclad/mac/hmac")
  ("ironclad/kdf/password-hash" "ironclad/core" "ironclad/digest/sha256")
  ("ironclad/kdf/pkcs5" "ironclad/core")
  ("ironclad/kdf/scrypt" "ironclad/core" "ironclad/cipher/salsa20"
   "ironclad/digest/sha256" "ironclad/kdf/pkcs5")
  ("ironclad/kdfs" "ironclad/core" "ironclad/kdf/argon2" "ironclad/kdf/bcrypt"
   "ironclad/kdf/hmac" "ironclad/kdf/pkcs5" "ironclad/kdf/password-hash"
   "ironclad/kdf/scrypt")
  ("ironclad/mac/blake2-mac" "ironclad/core" "ironclad/digest/blake2")
  ("ironclad/mac/blake2s-mac" "ironclad/core" "ironclad/digest/blake2s")
  ("ironclad/mac/cmac" "ironclad/core")
  ("ironclad/mac/gmac" "ironclad/core")
  ("ironclad/mac/hmac" "ironclad/core")
  ("ironclad/mac/poly1305" "ironclad/core")
  ("ironclad/mac/siphash" "ironclad/core")
  ("ironclad/mac/skein-mac" "ironclad/core" "ironclad/cipher/threefish"
   "ironclad/digest/skein")
  ("ironclad/macs" "ironclad/core" "ironclad/mac/blake2-mac"
   "ironclad/mac/blake2s-mac" "ironclad/mac/cmac" "ironclad/mac/hmac"
   "ironclad/mac/gmac" "ironclad/mac/poly1305" "ironclad/mac/siphash"
   "ironclad/mac/skein-mac")
  ("ironclad/prng/fortuna" "ironclad/core" "ironclad/cipher/aes"
   "ironclad/digest/sha256")
  ("ironclad/prngs" "ironclad/core" "ironclad/prng/fortuna")
  ("ironclad/public-key/curve25519" "ironclad/core")
  ("ironclad/public-key/curve448" "ironclad/core")
  ("ironclad/public-key/dsa" "ironclad/core")
  ("ironclad/public-key/ed25519" "ironclad/core" "ironclad/digest/sha512")
  ("ironclad/public-key/ed448" "ironclad/core" "ironclad/digest/sha3")
  ("ironclad/public-key/elgamal" "ironclad/core")
  ("ironclad/public-key/rsa" "ironclad/core")
  ("ironclad/public-key/secp256k1" "ironclad/core")
  ("ironclad/public-key/secp256r1" "ironclad/core")
  ("ironclad/public-key/secp384r1" "ironclad/core")
  ("ironclad/public-key/secp521r1" "ironclad/core")
  ("ironclad/public-keys" "ironclad/core" "ironclad/public-key/dsa"
   "ironclad/public-key/rsa" "ironclad/public-key/elgamal"
   "ironclad/public-key/curve25519" "ironclad/public-key/curve448"
   "ironclad/public-key/ed25519" "ironclad/public-key/ed448"
   "ironclad/public-key/secp256k1" "ironclad/public-key/secp256r1"
   "ironclad/public-key/secp384r1" "ironclad/public-key/secp521r1")
  ("iterate" "asdf")
  ("lack" "lack-component" "lack-util")
  ("lack-component")
  ("lack-middleware-backtrace" "uiop")
  ("lack-util" "ironclad/core")
  ("lisp-namespace" "alexandria")
  ("lwcells" "alexandria" "named-closure" "damn-fast-stable-priority-queue")
  ("mgl-pax-bootstrap")
  ("named-closure" "closer-mop" "alexandria" "serapeum" "iterate"
   "trivial-cltl2")
  ("named-readtables" "mgl-pax-bootstrap")
  ("parse-declarations-1.0")
  ("parse-number")
  ("puri" "asdf")
  ("quri" "babel" "alexandria" "split-sequence" "cl-utilities" "idna")
  ("salza2" "asdf" "trivial-gray-streams")
  ("serapeum" "alexandria" "trivia" "split-sequence" "string-case"
   "parse-number" "trivial-garbage" "bordeaux-threads" "global-vars"
   "trivial-file-size" "trivial-macroexpand-all" "serapeum/portability"
   "serapeum/macro-tools" "serapeum/types" "serapeum/iter"
   "serapeum/control-flow" "serapeum/binding" "serapeum/definitions"
   "serapeum/defining-types" "serapeum/conditions" "serapeum/op" "serapeum/box"
   "serapeum/queue")
  ("serapeum/binding" "alexandria" "serapeum/macro-tools" "trivia")
  ("serapeum/box" "alexandria" "serapeum/types" "trivia")
  ("serapeum/conditions" "alexandria")
  ("serapeum/control-flow" "alexandria" "introspect-environment"
   "serapeum/binding" "serapeum/macro-tools" "serapeum/types" "string-case"
   "trivia")
  ("serapeum/defining-types" "alexandria" "bordeaux-threads"
   "serapeum/control-flow" "serapeum/definitions" "serapeum/macro-tools"
   "serapeum/types" "trivia")
  ("serapeum/definitions" "alexandria" "global-vars" "serapeum/iter"
   "serapeum/macro-tools" "trivia")
  ("serapeum/iter" "alexandria" "parse-declarations-1.0")
  ("serapeum/macro-tools" "parse-declarations-1.0" "introspect-environment"
   "trivia" "trivial-cltl2")
  ("serapeum/op" "alexandria")
  ("serapeum/portability" "alexandria" "trivia")
  ("serapeum/queue" "alexandria" "serapeum/types" "trivia")
  ("serapeum/types" "serapeum/portability" "serapeum/macro-tools")
  ("split-sequence")
  ("string-case")
  ("swap-bytes" "trivial-features")
  ("trivia" "trivia.balland2006")
  ("trivia.balland2006" "trivia.trivial" "type-i" "iterate" "alexandria")
  ("trivia.level0" "alexandria")
  ("trivia.level1" "trivia.level0")
  ("trivia.level2" "trivia.level1" "lisp-namespace" "closer-mop"
   "trivial-cltl2")
  ("trivia.trivial" "trivia.level2")
  ("trivial-cltl2")
  ("trivial-features" "asdf")
  ("trivial-file-size" "uiop")
  ("trivial-garbage")
  ("trivial-gray-streams")
  ("trivial-macroexpand-all")
  ("trivial-package-local-nicknames" "asdf")
  ("type-i" "introspect-environment" "alexandria" "trivia.trivial"
   "lisp-namespace")
  ("usocket" "split-sequence" "babel" "iolib")
  ("xpath" "cxml" "parse-number" "cl-ppcre" "yacc")
  ("yacc")
  ("zip" "salza2" "trivial-gray-streams" "babel" "cl-fad")))
