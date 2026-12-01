;;;; fs-fat.asd -- ASDF system definition for the FAT32 and exFAT libraries.
;;;;
;;;;   (asdf:load-system "fs-fat")
;;;;
;;;; The package FS-FAT is defined in lib/fat32.lisp, which must load before
;;;; lib/exfat.lisp, hence :serial.  (asdf:test-system "fs-fat"), which bin/test runs,
;;;; is test/offline-test.lisp: no host tools.  The other harnesses under test/ need
;;;; host tools (mkfs, fsck, mtools) and are run by hand with the scripts in test/.

(defsystem "fs-fat"
  :description "Pure Common Lisp FAT32 and exFAT readers and writers, with a device layer for crash testing."
  :author "ynniv"
  :version "0.1.0"
  :serial t
  :components ((:file "lib/fat32")
               (:file "lib/exfat"))
  :in-order-to ((test-op (test-op "fs-fat/test"))))

(defsystem "fs-fat/test"
  :description "fs-fat's offline tests: volumes it formats, written and read back, no host tools."
  :depends-on ("fs-fat")
  :components ((:file "test/offline-test"))
  ;; RUN signals an error on a failure: test-op ignores what PERFORM returns.
  :perform (test-op (o c) (uiop:symbol-call :fs-fat.offline-test :run)))
