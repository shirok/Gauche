;;;
;;; gauche.ffi.ffiaux - Auxiliary functions for FFI
;;;
;;;   Copyright (c) 2026  Shiro Kawai  <shiro@acm.org>
;;;
;;;   Redistribution and use in source and binary forms, with or without
;;;   modification, are permitted provided that the following conditions
;;;   are met:
;;;
;;;   1. Redistributions of source code must retain the above copyright
;;;      notice, this list of conditions and the following disclaimer.
;;;
;;;   2. Redistributions in binary form must reproduce the above copyright
;;;      notice, this list of conditions and the following disclaimer in the
;;;      documentation and/or other materials provided with the distribution.
;;;
;;;   3. Neither the name of the authors nor the names of its contributors
;;;      may be used to endorse or promote products derived from this
;;;      software without specific prior written permission.
;;;
;;;   THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
;;;   "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
;;;   LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
;;;   A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
;;;   OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;;   SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
;;;   TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
;;;   PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
;;;   LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
;;;   NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;;;   SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
;;;

;; This is a submodule of gauche.ffi and not meant to be used directly.

(define-module gauche.ffi.ffiaux
  (use util.match)
  (export native-alloc
          native-array-alloc
          native-free

          <FILE*>
          port->FILE*
          close-FILE*))
(select-module gauche.ffi.ffiaux)

;; Delay loading gauche.native-type to avoid build-time dependency.
(autoload gauche.native-type
          c-aggregate-type? make-c-pointer-type make-c-opaque-pointer-type
          make-c-array-type
          native-type)
(autoload gauche.threads
          make-thread thread-start! thread-join!)

(inline-stub
 (.include "gauche/priv/typeP.h")
 (.include <fcntl.h>)

 (declare-stub-type <native-handle> ScmNativeHandle*))

;;;
;;;  Raw memory
;;;

(define-cproc %native-alloc (size::<fixnum> type::<native-type>)
  ;; NB: malloc(0) may return NULL on some platforms.
  (let* ([p::void* (malloc (?: (== size 0) 1 size))]
         [attrs (SCM_LIST1 (Scm_Cons 'malloc '#t))])
    (when (== p NULL)
      (Scm_Error "malloc failed (size %ld)" size))
    (return
     (Scm__MakeNativeHandle p
                            type
                            (-> type name)
                            p
                            (+ p size)
                            SCM_UNDEFINED
                            attrs
                            0))))

(define (native-alloc size-or-type)
  (assume-type size-or-type (</> <fixnum> <native-type>))
  (let ([realsize (typecase size-or-type
                    [<fixnum> size-or-type]
                    [<native-type> (~ size-or-type'size)])]
        [ptype (make-c-pointer-type
                (if (is-a? size-or-type <native-type>)
                  size-or-type
                  <void>))])
    (%native-alloc realsize ptype)))

;; DIMENSIONS is a fixnum or a list of fixnums.  '*' is not allowed.
;; If an element type is given, returns a pointer to the array.  If only
;; an element size is given, returns void*.
(define (native-array-alloc element-size-or-type dimensions)
  (assume-type element-size-or-type (</> <fixnum> <native-type>))
  (let1 dims (if (list? dimensions) dimensions (list dimensions))
    (unless (and (pair? dims)
                 (every (^d (and (fixnum? d) (>= d 0))) dims))
      (error "Array dimensions must be a nonnegative fixnum or a nonempty list \
              of nonnegative fixnums, but got:" dimensions))
    (cond [(is-a? element-size-or-type <native-type>)
           (unless (~ element-size-or-type'bounded?)
             (error "Array element type must have a fixed size, but got:"
                    element-size-or-type))
           (native-alloc (make-c-array-type element-size-or-type dims))]
          [(>= element-size-or-type 0)
           (native-alloc (fold * element-size-or-type dims))]
          [else
           (error "Array element size must be nonnegative, but got:"
                  element-size-or-type)])))

(define-cproc native-free (handle::<native-handle>) ::<void>
  (unless (SCM_C_POINTER_TYPE_P (-> handle type))
    (Scm_Error "C-pointer handle required, but got: %S" handle))
  (when (== (-> handle ptr) NULL)
    (return))                           ;freeing a NULL ptr is a nop.
  (when (SCM_FALSEP (Scm_Assq 'malloc (-> handle attrs)))
    (Scm_Error "Attempt to free a handle which is not malloc'ed: %S"
               handle))
  (unless (SCM_FALSEP (Scm_Assq 'freed (-> handle attrs)))
    (Scm_Error "Attempt to free an already-freed handle: %S"
               handle))
  (set! (-> handle attrs)
        (Scm_Acons 'freed '#t (-> handle attrs)))
  (free (-> handle ptr)))

;;;
;;;  FILE*
;;;

;; Since Gauche implements its own buffered I/O integrated with
;; Scheme ports, we don't recommend using FILE*.  However, many
;; foreign functions provide APIs taking it, so having this is
;; convenient to quickly adopt foreign libraries.

;; We represent FILE* as a native pointer to an opaque type.
(define-type <FILE*> (make-c-opaque-pointer-type 'FILE))

;; Internal fn to connect the given fd to a FILE*.  If fd is output, the caller
;; must have flushed it before calling this.  The FILE*'s fd is
;; marked close-on-exec, for a child process has no use of it, and if it kept
;; the fd open, the other end of a pipe or a socket couldn't see EOF.
(define-cproc %port->FILE* (port::<port> ; only used for error messages
                            fd::<int>)
  (let* ([fd2::int -1]
         [fp::FILE* NULL])
    (.if (defined F_DUPFD_CLOEXEC)
      (set! fd2 (fcntl fd F_DUPFD_CLOEXEC 0))
      (set! fd2 (dup fd)))
    (when (< fd2 0)
      (Scm_SysError "dup failed for port %S" port))
    (set! fp (fdopen fd2 (?: (SCM_IPORTP port) "r" "w")))
    (when (== fp NULL)
      (close fd2)
      (Scm_SysError "fdopen failed for port %S" port))
    (return
     (Scm_MakeNativeHandleSimple fp (.cref '<FILE*>
                                           (.module 'gauche.ffi.ffiaux))))))

(define-cproc %set-cloexec! (fd::<int>) ::<void>
  (.if (defined FD_CLOEXEC)
    (when (< (fcntl fd F_SETFD FD_CLOEXEC) 0)
      (Scm_SysError "fcntl(F_SETFD) failed on fd %d" fd))
    (cast void fd)))

(define-cproc %handle-attr-ref (handle::<native-handle> key)
  (let* ([p (Scm_Assq key (-> handle attrs))])
    (return (?: (SCM_PAIRP p) (SCM_CDR p) SCM_FALSE))))

(define-cproc %handle-attr-push! (handle::<native-handle> key val) ::<void>
  (set! (-> handle attrs) (Scm_Acons key val (-> handle attrs))))

;; When converting non-file port to FILE*, we create a system pipe and run
;; the thread on the other end to read from or write to the given port.

;; The thread runs "copier", which copies port but need to take care of
;; error situations.  Here, PIPE is the port connected to the pipe,
;; and it must be eq? to either SRC or DST.
;; All the errors in the thread is caught, and the first error is saved
;; in ERRBOX.  close-FILE* will check it and reraise.
(define (%make-copier src dst pipe port close-original errbox)
  (define (save-error! e)
    (unless (unbox errbox) (set-box! errbox e)))
  (define (broken-pipe? e)
    (and (<system-error> e) (eqv? (~ e'errno) EPIPE)))
  (^[]
    (guard (e [(and (eq? pipe dst) (broken-pipe? e))
               #f]       ; FILE* is closed before reading everything; that's ok.
              [else (save-error! e)])
      (copy-port src dst))
    ;; If the other end is already closed, flushing the remaining data fails
    ;; and leaves the port open.  The second attempt skips flushing.
    (guard (e [(<system-error> e) (close-port pipe)])
      (close-port pipe))
    (when close-original
      (guard (e [else (save-error! e)])
        (close-port port)))))

;; Key of the handle's attrs to keep info about the copier.
(define *copier-key* (string->uninterned-symbol "copier"))

;; Connect FILE* to FILE-END of the pipe, and start a thread that runs
;; COPIER-THUNK, which takes care of PIPE-END, the other end of the pipe.
;; FILE-END is closed, since FILE* uses dup'ed fd.  If %port->FILE* fails,
;; PIPE-END is also closed.
;; The handle's attrs keeps (FILE-END <thread> ERRBOX) for close-FILE*, with
;; *copier-key* as the key.
;; FILE-END is only used to know the direction of FILE*.
;; Both ends are marked close-on-exec to ensure the thread see EOF/EPIPE
;; even when the child process is fork/execed and running.
(define (%make-piped-FILE* file-end pipe-end copier-thunk errbox)
  (unwind-protect
      (rlet1 fp (guard (e [else (close-port pipe-end) (raise e)])
                  (%set-cloexec! (port-file-number file-end))
                  (%set-cloexec! (port-file-number pipe-end))
                  (%port->FILE* file-end (port-file-number file-end)))
        (let1 thread (make-thread copier-thunk)
          (%handle-attr-push! fp *copier-key* (list file-end thread errbox))
          (thread-start! thread)))
    (close-port file-end)))

(define (port->FILE* port :key (close-original #t))
  (assume-type port <port>)
  (when (output-port? port) (flush port))
  (cond [(port-file-number port)
         => (^[fd] (begin0 (%port->FILE* port fd)
                     (when close-original
                       (close-port port))))]
        [(input-port? port)
         (let1 errbox (box #f)
           (receive (in out) (sys-pipe)
             (%make-piped-FILE*
              in out (%make-copier port out out port close-original errbox)
              errbox)))]
        ;; TODO: We may need to support bidirectional ports in the future.
        [else
         (let1 errbox (box #f)
           (receive (in out) (sys-pipe)
             (%make-piped-FILE*
              out in (%make-copier in port in port close-original errbox)
              errbox)))]))

(define-cproc %close-FILE* (handle::<native-handle>) ::<void>
  (let* ([fp::FILE* (Scm_NativeHandlePtr handle)])
    (when (== fp NULL)
      (Scm_Error "close-FILE* got a null pointer: %S" handle))
    (when (!= (fclose fp) 0)
      (Scm_SysError "fclose failed on %S" handle))))

(define (close-FILE* handle)
  (assume (of-type? handle <FILE*>))
  ;; If both fclose() and the copier fail, the latter takes precedence, for
  ;; it's likely to be the cause of the former.
  (unwind-protect (%close-FILE* handle)
    (and-let1 copier (%handle-attr-ref handle *copier-key*)
      ;; For output, wait until all data is written to the port.  The copier
      ;; finishes since it sees EOF after fclose().  For input, we don't wait,
      ;; for the copier may be blocked on reading the port.
      (match-let1 (file-end thread errbox) copier
        (when (output-port? file-end) (thread-join! thread))
        (and-let1 e (unbox errbox) (raise e))))))
