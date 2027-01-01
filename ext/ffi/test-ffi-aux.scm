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
(use gauche.process)
(use gauche.uvector)
(use gauche.threads)
(use gauche.vport)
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

(test* "read_file via port->FILE* (real file)" *test-content*
       (begin
         (string->file *test-file* *test-content*)
         (call-with-input-file *test-file*
           (^p (let* ([fp (port->FILE* p)]
                      [s (read_file fp)])
                 (close-FILE* fp)
                 s)))))

(test* "write_file via port->FILE* (real file)" *test-content*
       (begin
         (remove-files *test-file*)
         (call-with-output-file *test-file*
           (^p (let1 fp (port->FILE* p)
                 (write_file fp *test-content*)
                 (close-FILE* fp))))
         (file->string *test-file*)))

(test* "read_file via port->FILE* (string port)" *test-content*
       (let* ([fp (port->FILE* (open-input-string *test-content*))]
              [s (read_file fp)])
         (close-FILE* fp)
         s))

(test* "write_file via port->FILE* (string port)" *test-content*
       (let* ([out (open-output-string)]
              [fp (port->FILE* out)])
         (write_file fp *test-content*)
         (close-FILE* fp)
         (get-output-string out)))

;; The copier thread must close the original port even if copying fails.
(let ()
  (define (oops . _) (error "oops"))
  ;; The port is closed asynchronously, so wait for it for up to 5s.
  (define (wait-closed port)
    (let loop ([n 500])
      (cond [(port-closed? port) #t]
            [(= n 0) #f]
            [else (sys-nanosleep #e1e7) (loop (- n 1))])))
  (test* "copier cleanup (input fully read)" #t
         (let* ([in (open-input-string "abc")]
                [fp (port->FILE* in)])
           (read_file fp)
           (close-FILE* fp)
           (wait-closed in)))
  (test* "copier cleanup (large unread input)" #t
         (let* ([in (open-input-string (make-string 1000000 #\a))]
                [fp (port->FILE* in)])
           (close-FILE* fp)
           (wait-closed in)))
  (test* "copier cleanup (small input after close-FILE*)" #t
         (let* ([closed #f]
                [data '(97 98 99)]
                [in (make <virtual-input-port>
                      :getb (^[]
                              (until closed (sys-nanosleep #e1e7))
                              (if (null? data) (eof-object) (pop! data))))]
                [fp (port->FILE* in)])
           (close-FILE* fp)
           (set! closed #t)
           (wait-closed in)))
  (test* "copier cleanup (input port error)" #t
         (let* ([in (make <virtual-input-port> :getb oops)]
                [fp (port->FILE* in)])
           (begin0 (wait-closed in)
             (guard (e [else #f]) (close-FILE* fp)))))
  (test* "copier cleanup (output port error)" #t
         (let* ([out (make <virtual-output-port> :putb oops)]
                [fp (port->FILE* out)])
           (write_file fp "abc")
           (guard (e [else #f]) (close-FILE* fp))
           (wait-closed out))))

;; Synchronization with the copier thread
(let ()
  (define (oops . _) (error "oops"))
  (define (slow-port :optional (on-putb (^[] #f)))
    (make <virtual-output-port>
      :putb (^b (on-putb) (sys-nanosleep #e1e7))))
  ;; Run thunk in a thread, and returns 'timeout if it doesn't finish in 5s.
  (define (run-with-timeout thunk)
    (thread-join! (thread-start! (make-thread thunk)) 5 'timeout))

  (test* "close-FILE* waits for output" '(10 #t)
         (let* ([count 0]
                [out (slow-port (^[] (inc! count)))]
                [fp (port->FILE* out)])
           (write_file fp "0123456789")
           (close-FILE* fp)
           (list count (port-closed? out))))
  (test* "close-FILE* waits for output (close-original #f)" '("abc" #f)
         (let* ([out (open-output-string)]
                [fp (port->FILE* out :close-original #f)])
           (write_file fp "abc")
           (close-FILE* fp)
           (list (get-output-string out) (port-closed? out))))
  (test* "close-FILE* reports output port error"
         (test-error <error> #/^oops$/)
         (let1 fp (port->FILE* (make <virtual-output-port> :putb oops))
           (write_file fp "abc")
           (close-FILE* fp)))
  (test* "close-FILE* reports output port error (fclose also fails)"
         (test-error <error> #/^oops$/)
         (let1 fp (port->FILE* (make <virtual-output-port> :putb oops))
           (write_file fp (make-string 1000000 #\a))
           (write_file fp "abc")
           (close-FILE* fp)))
  (test* "close-FILE* reports input port error"
         (test-error <error> #/^oops$/)
         (let1 fp (port->FILE* (make <virtual-input-port> :getb oops))
           (read_file fp)
           (close-FILE* fp)))
  (test* "close-FILE* doesn't wait for blocked input" 'ok
         (let* ([stop #f]
                [in (make <virtual-input-port>
                      :getb (^[]
                              (until stop (sys-nanosleep #e1e7))
                              (eof-object)))]
                [fp (port->FILE* in)])
           (begin0 (run-with-timeout (^[] (close-FILE* fp) 'ok))
             (set! stop #t))))
  (test* "close-FILE* called from the port's callback" 'ok
         (let* ([fp #f]
                [result #f]
                [in (make <virtual-input-port>
                      :getb (^[] (eof-object))
                      :close (^[]
                               (until fp (sys-nanosleep #e1e7))
                               (close-FILE* fp)
                               (set! result 'ok)))])
           (set! fp (port->FILE* in))
           (run-with-timeout
            (^[] (until result (sys-nanosleep #e1e7)) result))))
  (cond-expand
   [gauche.os.windows]
   [else
    (test* "close-FILE* with live child process" '(ok "abc")
           (let* ([out (open-output-string)]
                  [fp (port->FILE* out)]
                  [p (run-process '(sleep 30))])
             (write_file fp "abc")
             (let1 r (run-with-timeout (^[] (close-FILE* fp) 'ok))
               (process-kill p)
               (process-wait p)
               (list r (get-output-string out)))))]))

;; FILE*'s fd and the pipe must not be inherited by child processes.
(cond-expand
 [gauche.os.windows]
 [else
  (let ()
    (define (with-child thunk)
      (let1 p (run-process '(sleep 30))
        (unwind-protect (thunk)
          (process-kill p)
          (process-wait p))))
    (define (run-with-timeout thunk)
      (thread-join! (thread-start! (make-thread thunk)) 5 'timeout))
    (test* "close-on-exec (port with fd)" "abc"
           (receive (in out) (sys-pipe)
             (let1 fp (port->FILE* out)
               (with-child
                (^[]
                  (write_file fp "abc")
                  (close-FILE* fp)
                  (run-with-timeout (^[] (port->string in))))))))
    (test* "close-on-exec (output port without fd)" #t
           (let* ([out (open-output-string)]
                  [fp (port->FILE* out)])
             (with-child
              (^[]
                (close-FILE* fp)
                (run-with-timeout
                 (^[] (until (port-closed? out) (sys-nanosleep #e1e7)) #t))))))
    (test* "close-on-exec (input port without fd)" "abc"
           (let* ([go #f]
                  [data '(97 98 99)]
                  [in (make <virtual-input-port>
                        :getb (^[]
                                (until go (sys-nanosleep #e1e7))
                                (if (null? data) (eof-object) (pop! data))))]
                  [fp (port->FILE* in)])
             (with-child
              (^[]
                (set! go #t)
                (begin0 (run-with-timeout (^[] (read_file fp)))
                  (close-FILE* fp)))))))])

;; Make dup() fail by lowering fd limit, and see if we don't leak the pipe.
(cond-expand
 [gauche.sys.getrlimit
  (let ()
    (define (next-fds)
      (receive (in out) (sys-pipe)
        (begin0 (list (port-file-number in) (port-file-number out))
          (close-port in)
          (close-port out))))
    (define (try port)
      (let ([fds (next-fds)])
        (receive (soft hard) (sys-getrlimit RLIMIT_NOFILE)
          (let1 r (unwind-protect
                      (begin
                        (sys-setrlimit RLIMIT_NOFILE (+ (apply max fds) 1) hard)
                        (guard (e [(<system-error> e) (~ e'errno)])
                          (port->FILE* port)
                          'no-error))
                    (sys-setrlimit RLIMIT_NOFILE soft hard))
            (list (eqv? r EMFILE)
                  (equal? fds (next-fds))
                  (port-closed? port))))))
    (test* "port->FILE* dup failure (input)" '(#t #t #f)
           (try (open-input-string "abc")))
    (test* "port->FILE* dup failure (output)" '(#t #t #f)
           (try (open-output-string))))]
 [else])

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

(let ()
  (define (alloc-type . args)
    (let* ([h (apply native-array-alloc args)]
           [t (~ h'type)])
      (native-free h)
      t))
  (define (region-size . args)          ;in bytes
    (let* ([h (apply native-array-alloc args)]
           [p (cast-handle 'int8_t* h)])
      (begin0 (find (^n (guard (e [else #t]) (c-pointer-add p (+ n 1)) #f))
                    (iota 1000))
        (native-free h))))

  (test* "native-array-alloc type, single dimension" #t
         (equal? (alloc-type <int32> 4) (native-type '((.array int32_t (4)) *))))
  (test* "native-array-alloc type, list dimension" #t
         (equal? (alloc-type <int32> '(4)) (native-type '((.array int32_t (4)) *))))
  (test* "native-array-alloc type, multi dimensions" #t
         (equal? (alloc-type <int32> '(2 3))
                 (native-type '((.array int32_t (2 3)) *))))
  (test* "native-array-alloc size" #t
         (equal? (alloc-type 4 '(2 3)) (native-type 'void*)))
  (test* "native-array-alloc region" '(16 24 24 7 0 0)
         (list (region-size <int32> 4)
               (region-size <int32> '(2 3))
               (region-size 4 '(2 3))
               (region-size 1 7)
               (region-size <int32> 0)
               (region-size 0 3))))

(test* "native-array-alloc access" '((0 1 2) (10 11 12))
       (let* ([h (native-array-alloc <int32> '(2 3))]
              [a (native* h)])
         (dotimes [i 2]
           (dotimes [j 3]
             (set! (native-aref a i j) (+ (* i 10) j))))
         (begin0
           (map (^i (map (^j (native-aref a i j)) (iota 3))) (iota 2))
           (native-free h))))

(test* "native-array-alloc of structs" '(1 2 3)
       (let* ([st (native-type '(.struct (a::int b::double)))]
              [h (native-array-alloc st 3)]
              [a (native* h)])
         (dotimes [i 3] (set! (native. (native-aref a i) 'a) (+ i 1)))
         (begin0
           (map (^i (native. (native-aref a i) 'a)) (iota 3))
           (native-free h))))

(test* "native-array-alloc of pointers" #t
       (let* ([h (native-array-alloc (native-type 'int*) 2)]
              [a (native* h)])
         (set! (native-aref a 1) (null-pointer-handle (native-type 'int*)))
         (begin0 (null-pointer-handle? (native-aref a 1))
           (native-free h))))

(dolist [dims '(* (*) (* 3) (3 *) () -1 (2 -1) (2 . 3) 1.0 #f)]
  (test* #"native-array-alloc bad dimensions ~dims (type)"
         (test-error <error> #/Array dimensions must be/)
         (native-array-alloc <int> dims))
  (test* #"native-array-alloc bad dimensions ~dims (size)"
         (test-error <error> #/Array dimensions must be/)
         (native-array-alloc 4 dims)))
(test* "native-array-alloc negative element size"
       (test-error <error> #/must be nonnegative/)
       (native-array-alloc -4 2))
(test* "native-array-alloc unbounded element"
       (test-error <error> #/must have a fixed size/)
       (native-array-alloc (native-type '(.array int (*))) 2))
(test* "native-array-alloc size overflow (type)" (test-error)
       (native-array-alloc <int> (list (greatest-fixnum) 2)))
(test* "native-array-alloc size overflow (size)" (test-error)
       (native-array-alloc 4 (list (greatest-fixnum) 2)))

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
