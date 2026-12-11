;;
;; testing gauche.ffi.ffiaux
;;

(use gauche.test)
(use file.util)
(use srfi.13)

(test-start "FFI aux")

(use gauche.ffi)
(use gauche.ffi.ffiaux)
(use gauche.native-type)
(use gauche.uvector)
(test-module 'gauche.ffi.ffiaux)

;;;---------------------------------------------------
(test-section "FILE*")

(define *test-file* "test-ffi-aux.o")
(define *test-content*
  (string-concatenate
   (map (^i (format "Line ~d: The quick brown fox jumps over the lazy dog.\n" i))
        (iota 100))))

(define-module ffi-aux-test-sandbox
  (use gauche.ffi)
  (with-ffi (dlopen "./ffiaux") ()
    (define-c-function read_file `(,<FILE*>) 'c-string)
    (define-c-function write_file `(,<FILE*> c-string) 'void))
  (export read_file write_file))
(import ffi-aux-test-sandbox)

(remove-files *test-file*)

(test* "read_file via port->FILE*" *test-content*
       (begin
         (string->file *test-file* *test-content*)
         (call-with-input-file *test-file*
           (^p (let* ([fp (port->FILE* p)]
                      [s (read_file fp)])
                 (close-FILE* fp)
                 s)))))

(test* "write_file via port->FILE*" *test-content*
       (begin
         (remove-files *test-file*)
         (call-with-output-file *test-file*
           (^p (let1 fp (port->FILE* p)
                 (write_file fp *test-content*)
                 (close-FILE* fp))))
         (file->string *test-file*)))

(test* "port->FILE* on non-file port"
       (test-error <error> #/port->FILE\* can only take/)
       (port->FILE* (open-input-string "abc")))

(test* "close-FILE* with wrong type" (test-error)
       (close-FILE* "foo"))

(test* "close-FILE* with null pointer"
       (test-error <error> #/null pointer/)
       (close-FILE* (null-pointer-handle)))

(remove-files *test-file*)

;;;---------------------------------------------------
(test-section "native-alloc and native-free")

(test* "native-alloc size / native-free" #t
       (begin (native-free (native-alloc 16)) #t))

(test* "native-alloc type / native-free" 42
       (let* ([h (native-alloc <int>)]
              [_ (set! (native* h) 42)]
              [v (native* h)])
         (native-free h)
         v))

(test* "native-alloc struct / native-free" '(#t 7 1.5)
       (let* ([st (native-type '(.struct (a::int b::double)))]
              [h (native-alloc st)])
         (set! (native. h 'a) 7)
         (set! (native. h 'b) 1.5)
         (begin0
           (list (eq? (c-pointer-type-pointee (~ h'type)) st)
                 (native. h 'a)
                 (native. (native* h) 'b))
           (native-free h))))

(test* "native-alloc array / native-free" '(#t 9)
       (let* ([at (native-type '(.array int (4)))]
              [h (native-alloc at)])
         (set! (native-aref (native* h) 2) 9)
         (begin0
           (list (eq? (c-pointer-type-pointee (~ h'type)) at)
                 (native-aref (native* h) 2))
           (native-free h))))

(test* "native-free twice"
       (test-error <error> #/already-freed/)
       (let1 h (native-alloc 8)
         (native-free h)
         (native-free h)))

(test* "native-free null pointer is nop" #t
       (begin (native-free (null-pointer-handle)) #t))

(test* "native-free null pointer of typed pointer is nop" #t
       (begin (native-free (null-pointer-handle (native-type 'int*))) #t))

(test* "native-free non-pointer handle"
       (test-error <error> #/C-pointer handle required/)
       (native-free (null-pointer-handle (native-type '(.function (int) int)))))

(test* "native-free non-malloc'ed handle"
       (test-error <error> #/not malloc'ed/)
       (native-free (cast-handle 'int32_t*
                                 (make-native-handle '(.array int32_t (*))
                                                     (s32vector 1 2 3)))))

(test* "native-free non-handle" (test-error)
       (native-free 3))

(test-end)
