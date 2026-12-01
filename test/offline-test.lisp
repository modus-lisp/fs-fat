;;;; test/offline-test.lisp -- the libraries against themselves, in the image, with no host
;;;; tools: volumes this library formats, written through it, then reopened cold from the
;;;; bytes and read back.  This is what bin/test runs.
;;;;
;;;; The test/run-*.sh runners go further and use mkfs.vfat, mtools and fsck.fat as the
;;;; oracle; they need those tools and stay out of bin/test.  exFAT has no formatter here,
;;;; so its checks are all in those runners.
;;;;
;;;; RUN signals an error if any check failed: test-op ignores what PERFORM returns.

(defpackage #:fs-fat.offline-test (:use #:cl #:fs-fat) (:export #:run))
(in-package #:fs-fat.offline-test)

(defvar *fails* 0)

(defun check (name ok)
  (format t "  ~:[FAIL~;ok  ~]  ~a~%" ok name)
  (unless ok (incf *fails*))
  ok)

(defun octets (n &optional (f (lambda (i) (mod (* i 7) 256))))
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (funcall f i)))))

(defun ascii (s) (map '(vector (unsigned-byte 8)) #'char-code s))

(defun names (v path) (sort (mapcar #'first (fat32-directory v path)) #'string<))

;;; ---- UTF-16 names ---------------------------------------------------------------------

(defun utf16-tests ()
  (format t "~&=== UTF-16 names ===~%")
  (check "ASCII is one unit" (equal (fs-fat::%utf16-encode "a") '(97)))
  (check "U+1F600 is the surrogate pair D83D DE00"
         (equal (fs-fat::%utf16-encode (string (code-char #x1F600))) '(#xD83D #xDE00)))
  (check "U+10FFFF is the surrogate pair DBFF DFFF"
         (equal (fs-fat::%utf16-encode (string (code-char #x10FFFF))) '(#xDBFF #xDFFF)))
  (check "a surrogate pair decodes to one character"
         (string= (fs-fat::%utf16-decode '(#xD83D #xDE00)) (string (code-char #x1F600))))
  (check "a lone high surrogate is kept as its own character"
         (= (char-code (char (fs-fat::%utf16-decode '(#xD83D 97)) 0)) #xD83D)))

;;; ---- FAT32: format, write, reopen -----------------------------------------------------

(defun unicode-corpus ()
  (list (format nil "caf~a.txt" (code-char 233))
        (format nil "smile~a.txt" (code-char #x1F600))
        (format nil "~a~a~a.txt" (code-char #x393) (code-char #x3B1) (code-char #x3B2))
        "Mixed Case Name.Text"
        "a name of exactly forty characters, long.txt"))

(defun fat32-tests ()
  (format t "~&=== FAT32: a formatted in-memory volume ===~%")
  ;; 40 MiB of 512-byte clusters: just over FAT32's 65525-cluster minimum
  (let* ((bytes (make-array (* 40 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0))
         (v (fat32-format (make-fat32-device bytes) :label "OFFLINE" :volume-id #x1234))
         (big (octets 300000))
         (corpus (unicode-corpus)))
    (check "a new volume is FAT32 with an empty root"
           (and (= (fat-type v) 32) (null (fat32-directory v "/"))))
    (fat32-mkdir v "/sub")
    (fat32-mkdir v "/sub/deeper")
    (fat32-write-file v "/sub/deeper/x.dat" (ascii "deep"))
    (fat32-write-file v "/big.bin" big)
    (fat32-write-file v "/empty.bin" (octets 0))
    (dolist (n corpus) (fat32-write-file v n (octets (length n))))
    (dotimes (i 300) (fat32-write-file v (format nil "/file-~4,'0d.dat" i) (ascii "x")))
    (fat32-write-file v "/gone.txt" (ascii "gone"))
    (fat32-delete v "/gone.txt")
    (fat32-write-file v "/old-name.txt" (ascii "renamed"))
    (fat32-rename v "/old-name.txt" "/sub/new-name.txt")
    (fat32-write-file v "/replaced.txt" (ascii "old contents"))
    (fat32-write-file v "/replaced.txt" (ascii "new"))
    ;; written in pieces: a stream of one reused buffer, and a push-style output handle
    (let ((k 0) (buf (make-array 4096 :element-type '(unsigned-byte 8))))
      (check "a stream of 100 pieces writes 100 * 3001 bytes"
             (= (* 100 3001)
                (fat32-write-file-stream
                 v "/stream.bin"
                 (lambda () (when (< k 100)
                              (incf k)
                              (fill buf (mod k 256))
                              (values buf 3001)))))))
    (let ((h (fat32-open-output v "/out.bin")))
      (dotimes (i 10) (fat32-write-output h big :start (* i 1000) :end (+ 5000 (* i 1000))))
      (check "an open output is not visible yet" (null (fat32-lookup v "/out.bin")))
      (check "closing the output returns its size" (= (fat32-close-output h) 50000)))
    (let ((h (fat32-open-output v "/aborted.bin")))
      (fat32-write-output h big)
      (fat32-close-output h :abort t))
    (check "a NEXT that signals leaves no file"
           (and (handler-case (progn (fat32-write-file-stream v "/broken" (lambda () (error "gone")))
                                     nil)
                  (error () t))
                (null (fat32-lookup v "/broken"))))
    (fat32-sync v)
    ;; cold: a fresh volume over a copy of the bytes
    (let ((w (fat32-open (copy-seq bytes))))
      (check "the root after a reopen"
             (equal (remove-if (lambda (n) (search "file-" n)) (names w "/"))
                    (sort (append (list "big.bin" "empty.bin" "out.bin" "replaced.txt" "stream.bin" "sub")
                                  (copy-list corpus))
                          #'string<)))
      (check "300 entries in a directory that spans clusters"
             (= 300 (count-if (lambda (n) (search "file-" n)) (names w "/"))))
      (check "a nested file" (equalp (fat32-read-file w "/sub/deeper/x.dat") (ascii "deep")))
      (check "a 300000-byte file" (equalp (fat32-read-file w "/big.bin") big))
      (check "an empty file" (equalp (fat32-read-file w "/empty.bin") #()))
      (check "a deleted file is gone" (null (fat32-lookup w "/gone.txt")))
      (check "a renamed file moved" (and (null (fat32-lookup w "/old-name.txt"))
                                         (equalp (fat32-read-file w "/sub/new-name.txt") (ascii "renamed"))))
      (check "a replaced file has the new contents" (equalp (fat32-read-file w "/replaced.txt") (ascii "new")))
      (check "an aborted output leaves no file" (null (fat32-lookup w "/aborted.bin")))
      (check "names above U+FFFF and long names read back exactly"
             (every (lambda (n) (equalp (fat32-read-file w n) (octets (length n)))) corpus))
      (check "lookup folds case, Latin-1 included"
             (fat32-lookup w (format nil "CAF~a.TXT" (code-char #xC9))))
      (let ((s (fat32-read-file w "/stream.bin")))
        (check "the streamed file" (and (= (length s) 300100)
                                        (= (aref s 0) 1) (= (aref s 300099) 100))))
      (check "the output handle's pieces, in order"
             (equalp (fat32-read-file w "/out.bin")
                     (apply #'concatenate '(vector (unsigned-byte 8))
                            (loop for i below 10 collect (subseq big (* i 1000) (+ 5000 (* i 1000)))))))
      (let ((h (fat32-open-input w "/big.bin")) (buf (make-array 9000 :element-type '(unsigned-byte 8))))
        (check "read-into: a range across clusters"
               (and (= 8000 (fat32-read-into h 4095 buf :start 7 :end 8007))
                    (equalp (subseq buf 7 8007) (subseq big 4095 12095))))
        (check "read-into: past the end reads what is there"
               (= 100 (fat32-read-into h 299900 buf)))))))

(defun block-device-tests ()
  (format t "~&=== FAT32: a block device over a sparse file ===~%")
  (let ((path (uiop:tmpize-pathname (merge-pathnames "fs-fat-offline.img" (uiop:temporary-directory))))
        (size (* 64 1024 1024)))
    (unwind-protect
         (with-open-file (stream path :direction :io :element-type '(unsigned-byte 8)
                                      :if-exists :overwrite :if-does-not-exist :create)
           (file-position stream (1- size)) (write-byte 0 stream)
           (flet ((dev ()
                    (make-fat32-block-device
                     size
                     (lambda (off n) (let ((v (make-array n :element-type '(unsigned-byte 8))))
                                       (file-position stream off) (read-sequence v stream) v))
                     (lambda (off src) (file-position stream off)
                       (write-sequence (coerce src '(vector (unsigned-byte 8))) stream))
                     (lambda () (finish-output stream)))))
             (let ((v (fat32-format (dev) :label "MODUS PKG" :hidden-sectors 2048)))
               (fat32-mkdir v "/pkgs")
               (fat32-write-file v "/pkgs/hello.lisp" (ascii "(print :hello)"))
               (fat32-write-file v "/big.bin" (octets 200000))
               (fat32-sync v))
             (let ((v (fat32-open-device (dev))))
               (check "files after a reopen" (equal (names v "/") '("big.bin" "pkgs")))
               (check "a small file" (equalp (fat32-read-file v "/pkgs/hello.lisp") (ascii "(print :hello)")))
               (check "a big file" (equalp (fat32-read-file v "/big.bin") (octets 200000))))))
      (ignore-errors (delete-file path)))))

;;; ---- FAT12: a formatted floppy --------------------------------------------------------

(defun fat12-tests ()
  (format t "~&=== FAT12: a 1.44 MB floppy ===~%")
  (let* ((bytes (make-array 1474560 :element-type '(unsigned-byte 8) :initial-element 0))
         (v (fat-format-floppy (make-fat32-device bytes) :label "FLOPPY")))
    (check "a floppy is FAT12" (= (fat-type v) 12))
    (fat32-mkdir v "/dir")
    (fat32-write-file v "/dir/inner.txt" (ascii "inner"))
    (fat32-write-file v "/A Long Name.text" (octets 70000))
    (fat32-write-file v "/short.txt" (ascii "x"))
    (fat32-rename v "/short.txt" "/dir/moved.txt")
    (fat32-sync v)
    (let ((w (fat-open (copy-seq bytes))))
      (check "reopened as FAT12" (= (fat-type w) 12))
      (check "the root" (equal (names w "/") '("A Long Name.text" "dir")))
      (check "a file across many 12-bit FAT entries"
             (equalp (fat32-read-file w "/A Long Name.text") (octets 70000)))
      (check "a subdirectory" (equal (names w "/dir") '("inner.txt" "moved.txt"))))
    ;; the root is a fixed region of 224 entries: filling it must signal, not overrun
    (check "a full fixed root signals"
           (handler-case (progn (dotimes (i 300) (fat32-write-file v (format nil "/F~3,'0d" i) (ascii "f")))
                                nil)
             (error () t)))))

(defun run ()
  (setf *fails* 0)
  (utf16-tests)
  (fat32-tests)
  (block-device-tests)
  (fat12-tests)
  (when (plusp *fails*) (error "fs-fat offline tests: ~d failures" *fails*))
  t)
