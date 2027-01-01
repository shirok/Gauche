;;;
;;; sequence.scm - sequence operations
;;;
;;;   Copyright (c) 2000-2025  Shiro Kawai  <shiro@acm.org>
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

;; This module defines an unified way to treat sequence-like objects
;; (that is, a collection object that can be accessed by integer index).
;; See also gauche.collection, that defines various mapping functions.

(define-module gauche.sequence
  (extend gauche.collection)
  (export referencer modifier subseq resect
          call-with-reverse-iterator call-with-reverse-iterators
          fold-right fold-left
          fold-with-index map-with-index map-to-with-index for-each-with-index
          find-index find-with-index group-sequence group-contiguous-sequence
          delete-neighbor-dups
          delete-neighbor-dups! delete-neighbor-dups-squeeze!
          sequence-copy! sequence-fill!
          sequence->kmp-stepper sequence-contains
          break-list-by-sequence! break-list-by-sequence
          common-prefix-to common-prefix
          inverse-permuter
          permute-to permute permute!
          unpermute-to unpermute unpermute!
          shuffle-to shuffle shuffle!)
  )
(select-module gauche.sequence)

;; used by shuffle
(autoload srfi.27 default-random-source random-source-make-integers)

(autoload srfi.152 string-fold-right)
(autoload scheme.vector vector-fold-right)

(define-method referencer ((obj <list>))   list-ref)
(define-method referencer ((obj <vector>)) vector-ref)
(define-method referencer ((obj <bitvector>)) bitvector-ref/int)
(define-method referencer ((obj <weak-vector>)) weak-vector-ref)
(define-method referencer ((obj <string>)) string-ref)

(define-method referencer ((obj <tree-map>))
  (define (ref o k from-right)
    (let loop ((i k) (iter ((with-module gauche.internal %tree-map-iter) o)))
      (cond [(zero? i) (receive (k v) (iter #f from-right) (cons k v))]
            [else (iter #f from-right) (loop (- i 1) iter)])))
  (^[o i . opt]
    (assume-type i <integer>)
    (let1 siz (tree-map-num-entries o)
      (cond [(or (< i 0) (<= siz i))
             (get-optional opt (error "index out of range:" i))]
            [(< (* i 2) siz) (ref o i #f)]
            [else (ref o (- siz i 1) #t)]))))

(define-method modifier ((obj <list>)) list-set!)
(define-method modifier ((obj <vector>)) vector-set!)
(define-method modifier ((obj <bitvector>)) bitvector-set!)
(define-method modifier ((obj <weak-vector>)) weak-vector-set!)
(define-method modifier ((obj <string>)) string-set!)

(define-method modifier   ((obj <sequence>)) ;fallback
  (errorf "Modifying ~a by index isn't supported." (class-of obj)))

;; ref and (setter ref) --------------------------------

(define-method ref ((obj <sequence>) (index <integer>))
  ((referencer obj) obj index))

(define-method ref ((obj <sequence>) (index <integer>) default)
  ((referencer obj) obj index default))

(define-method (setter ref) ((obj <sequence>) (index <integer>) value)
  ((modifier obj) obj index value))

;; subseq & resect -------------------------------------

(define-method subseq ((seq <sequence>))
  (subseq seq 0 (size-of seq)))

(define-method subseq ((seq <sequence>) start)
  (subseq seq start (size-of seq)))

(define-method subseq ((seq <sequence>) start end)
  (when (> start end)
    (errorf "start ~a must be smaller than or equal to end ~a" start end))
  (let1 size (- end start)
    (with-builder ((class-of seq) add! get :size size)
      (with-iterator (seq end? next :start start)
        (dotimes [i size (get)] (add! (next)))))))

;; NB: vector-copy allows start/end to fall outside of range
;; (the rest is filled with 'fill' argument).  But subseq doesn't
;; allow that for the consistency.
(define-method subseq ((seq <vector>))
  (vector-copy seq))
(define-method subseq ((seq <vector>) start)
  (assume (ineq 0 <= start <= (vector-length seq)))
  (vector-copy seq start))
(define-method subseq ((seq <vector>) start end)
  (assume (ineq 0 <= start <= end <= (vector-length seq)))
  (vector-copy seq start end))

(define-method subseq ((seq <bitvector>) . args)
  (apply bitvector-copy seq args))

(define-method (setter subseq) ((seq <sequence>) start vals)
  (with-iterator (vals end? next)
    (do ([index start (+ index 1)])
        [(end?)]
      (set! (ref seq index) (next)))))

(define-method (setter subseq) ((seq <sequence>) start end vals)
  (with-iterator (vals end? next)
    (do ([index start (+ index 1)])
        [(>= index end)]
      (when (end?) (error "not enough values for (setter subseq)" vals))
      (set! (ref seq index) (next)))))

(define-method (setter subseq) ((seq <vector>) start end (vals <vector>))
  (vector-copy! seq start vals 0 (- end start)))
(define-method (setter subseq) ((seq <bitvector>) start end (vals <bitvector>))
  (bitvector-copy! seq start vals 0 (- end start)))

(define-method resect ((seq <sequence>) start end)
  (let* ([siz (size-of seq)]
         [end (or end siz)])
    (assume (ineq 0 <= start <= end <= siz)
      "Invalid start/end index:" (list start end))
    (with-iterator (seq end? next)
      (with-builder ((class-of seq) add! get)
        (do ([index 0 (+ index 1)])
            [(>= index start)]
          (add! (next)))
        (do ([index start (+ index 1)])
            [(>= index end)]
          (next))
        (do ([index end (+ index 1)])
            [(>= index siz)]
          (add! (next)))
        (get)))))

(define-method resect ((seq <sequence>) start)
  (resect seq start #f))

(define-method resect ((lis <list>) start end)
  (if end
    (begin
      (assume (<= 0 start end))
      (let loop ([xs lis] [i start] [r '()])
        (cond [(null? xs) (reverse r)]
              [(zero? i) (reverse r (drop xs (- end start)))]
              [else (loop (cdr xs) (- i 1) (cons (car xs) r))])))
    (begin
      (assume (<= 0 start))
      (take* lis start))))

(define-method resect ((vec <vector>) start end)
  (let* ([siz (vector-length vec)]
         [end (or end siz)])
    (assume (ineq 0 <= start <= end <= siz)
      "Invalid start/end index:" (list start end))
    (rlet1 rvec (make-vector (- siz (- end start)))
      (vector-copy! rvec 0 vec 0 start)
      (vector-copy! rvec start vec end))))

(define-method resect ((str <string>) start end)
  (if end
    (begin
      (assume (<= 0 start end (string-length str)))
      (string-append (string-copy str 0 start)
                     (string-copy str end)))
    (begin
      (assume (<= 0 start (string-length str)))
      (string-copy str 0 start))))

;; sequence-copy! and sequence-fill! --------------------

(define-method sequence-copy! ((dst <sequence>) dstart src
                               :optional (sstart 0) send)
  (define *set! (modifier dst))
  (define *ref (referencer src))
  (define end_ (if (undefined? send) (size-of src) send))
  (when (> (+ dstart (- end_ sstart)) (size-of dst))
    (errorf "Source ~s [~s,~s] so too long to copy into ~s @~s"
            src sstart end_ dst dstart))
  (do ([i dstart (+ i 1)]
       [j sstart (+ j 1)])
      [(>= j end_) (undefined)]
    (*set! dst i (*ref src j))))
(define-method sequence-copy! ((dst <string>) dstart src
                               :optional (sstart 0) send)
  ;; NB: string-copy! is in srfi.13, For now, we avoid depending on it.
  (define src_ (if (string? src) src (coerce-to <string> src)))
  (define end_ (if (undefined? send) (string-length src_) send))
  ((with-module gauche.internal %string-replace-body!)
   dst
   (string-append (substring dst 0 dstart)
                  (substring src_ sstart end_)
                  (substring dst (+ dstart (- end_ sstart))
                             (string-length dst))))
  (undefined))
(define-method sequence-copy! ((dst <vector>) dstart (src <vector>) . opts)
  (apply vector-copy! dst dstart src opts))

(define-method sequence-fill! ((dst <sequence>) elt :optional (start 0) end)
  (define *set! (modifier dst))
  (define end_ (if (undefined? end) (size-of dst) end))
  (do ([i start (+ i 1)])
      [(>= i end_) (undefined)]
    (*set! dst i elt)))

(define-method sequence-fill! ((dst <vector>) elt . opts)
  (apply vector-fill! dst elt opts))
(define-method sequence-fill! ((dst <string>) elt . opts)
  (apply string-fill! dst elt opts))

;; reverse iterator ------------------------------------

(define-method call-with-reverse-iterator ((str <string>) proc
                                           :key
                                           (start (string-cursor-start str))
                                           (end (string-cursor-end str))
                                           :allow-other-keys)
  (let ((start (string-index->cursor str start))
        (cur (string-index->cursor str end)))
    (proc (cut string-cursor<=? cur start)
          (^[]
            (set! cur (string-cursor-prev str cur))
            (string-ref str cur)))))

(define-syntax *vector-reverse-iter
  (syntax-rules ()
    [(_ %ref coll proc start end)
     (proc (cut <= end start)
           (^[] (%ref coll (dec! end))))]))

(define-syntax define-vector-reverse-iterator
  (er-macro-transformer
   (^[f r c]
     (let* ([type (cadr f)]
            [%class (r (symbol-append '< type '>))]
            [%length (r (symbol-append type '-length))]
            [%ref    (r (if (c (r type) (r'bitvector))
                          'bitvector-ref/int
                          (symbol-append type '-ref)))])
       (quasirename r
         `(define-method call-with-reverse-iterator ((coll ,%class) proc
                                                     ,':key
                                                     (start 0)
                                                     (end (,%length coll))
                                                     ,':allow-other-keys)
            (*vector-reverse-iter ,%ref coll proc start end)))))))

(define-vector-reverse-iterator vector)
(define-vector-reverse-iterator u8vector)
(define-vector-reverse-iterator s8vector)
(define-vector-reverse-iterator u16vector)
(define-vector-reverse-iterator s16vector)
(define-vector-reverse-iterator u32vector)
(define-vector-reverse-iterator s32vector)
(define-vector-reverse-iterator u64vector)
(define-vector-reverse-iterator s64vector)
(define-vector-reverse-iterator f16vector)
(define-vector-reverse-iterator f32vector)
(define-vector-reverse-iterator f64vector)
(define-vector-reverse-iterator c32vector)
(define-vector-reverse-iterator c64vector)
(define-vector-reverse-iterator c128vector)
(define-vector-reverse-iterator bitvector)
(define-vector-reverse-iterator weak-vector)

(define-method call-with-reverse-iterator ((coll <tree-map>) proc :allow-other-keys)
  (let ([eof-marker (cons #f #f)]
        [iter ((with-module gauche.internal %tree-map-iter) coll)])
    (receive (k v) (iter eof-marker #t)
      (proc (cut eq? k eof-marker)
            (^[] (begin0 (cons k v)
                   (set!-values (k v) (iter eof-marker #t))))))))

(define (call-with-reverse-iterators colls proc)
  (let loop ([colls colls]
             [eprocs '()]
             [nprocs '()])
    (if (null? colls)
      (proc (reverse! eprocs) (reverse! nprocs))
      (call-with-reverse-iterator
       (car colls)
       (^[end? next]
         (loop (cdr colls) (cons end? eprocs) (cons next nprocs)))))))

;; fold-right, fold-left ------------------------------------------

;;  (proc e1 (proc e2 ... (proc eN seed)))

(define-method fold-right (proc seed (seq <sequence>) . more)
  (if (null? more)
    (if (applicable? call-with-reverse-iterator (class-of seq) <bottom>)
      (call-with-reverse-iterator
       seq
       (^[end? next]
         (let loop ([acc seed])
           (if (end?)
             acc
             (loop (proc (next) acc))))))
      (with-iterator (seq end? next)
        (let rec ()
          (if (end?)
            seed
            (let1 elt (next)
              (proc elt (rec)))))))
    (let1 seqs (cons seq more)
      (if (every (^ (seq)
                   (applicable? call-with-reverse-iterator (class-of seq) <bottom>))
                 seqs)
        (call-with-reverse-iterators
         seqs
         (^[ends? nexts]
           (let loop ([acc seed])
             (if (any (cut <>) ends?)
               acc
               (loop (apply proc (append! (map (cut <>) nexts) (list acc))))))))
        (call-with-iterators
            seqs
          (^[ends? nexts]
            (let rec ()
              (if (any (cut <>) ends?)
                seed
                (let1 elts (map (cut <>) nexts)
                  (apply proc (append! elts (list (rec)))))))))))))

;; for list arguments, built-in fold-right is faster.
(define-method fold-right (proc seed (seq <list>))
  ((with-module gauche fold-right) proc seed seq))

(define-method fold-right (proc seed (seq1 <list>) (seq2 <list>))
  ((with-module gauche fold-right) proc seed seq1 seq2))

;; shortcut
(define-method fold-right (proc seed (seq <string>))
  (string-fold-right proc seed seq))

(define-method fold-right (proc seed (seq <vector>))
  (vector-fold-right (^ (r e) (proc e r)) seed seq))

(define-method fold-right (proc seed (seq1 <vector>) (seq2 <vector>))
  (vector-fold-right (^ (r e1 e2) (proc e1 e2 r)) seed seq1 seq2))

(define-method fold-left (proc seed (seq <sequence>) . more)
  (if (null? more)
    (fold (^[elt seed] (proc seed elt)) seed seq)
    (let1 num-elts (+ 1 (length more))
      (apply fold (^ args (receive (elts seed) (split-at args num-elts)
                            (apply proc (car seed) elts)))
             seed seq more))))

(define-method fold-left (proc seed (seq <list>))
  ((with-module gauche fold-left) proc seed seq))

;; mapping with index ------------------------------------

(define-method fold-with-index (proc knil (seq <sequence>) . more)
  (if (null? more)
    (with-iterator (seq end? next)
      (do ([i 0    (+ i 1)]
           [r knil (proc i (next) r)])
          [(end?) r]))
    (call-with-iterators
     (cons seq more)
     (^[ends? nexts]
       (do ([i 0    (+ i 1)]
            [r knil (apply proc i (fold-right (^[p r] (cons (p) r))
                                              (list r)
                                              nexts))])
           [(any (cut <>) ends?) r])))))

;; shortcut
(define-method fold-with-index (proc knil (seq <list>))
  (do ([i 0     (+ i 1)]
       [seq seq (cdr seq)]
       [r knil  (proc i (car seq) r)])
      [(null? seq) r]))

(define-method fold-with-index (proc knil (seq <vector>))
  (do ([len (vector-length seq)]
       [i 0 (+ i 1)]
       [r knil (proc i (vector-ref seq i) r)])
      [(= i len) r]))

(define-method map-with-index (proc (seq <sequence>) . more)
  (if (null? more)
    (with-iterator (seq end? next)
      (do ([i 0   (+ i 1)]
           [r '() (cons (proc i (next)) r)])
          [(end?) (reverse! r)]))
    (call-with-iterators
     (cons seq more)
     (^[ends? nexts]
       (do ([i 0   (+ i 1)]
            [r '() (cons (apply proc i (map (cut <>) nexts)) r)])
           [(any (cut <>) ends?) (reverse! r)])))))

;; shortcut
(define-method map-with-index (proc (seq <list>))
  (do ([i 0   (+ i 1)]
       [seq seq (cdr seq)]
       [r '() (cons (proc i (car seq)) r)])
      [(null? seq) (reverse! r)]))

(define-method map-with-index (proc (seq <vector>))
  (do ([len (vector-length seq)]
       [i 0   (+ i 1)]
       [r '() (cons (proc i (vector-ref seq i)) r)])
      [(= i len) (reverse! r)]))

(define-method map-to-with-index (class proc (seq <sequence>) . more)
  (if (null? more)
      (with-builder (class add! get :size (size-of seq))
        (with-iterator (seq end? next)
          (do ([i 0   (+ i 1)])
              [(end?) (get)]
            (add! (proc i (next))))))
      (with-builder (class add! get :size (maybe-minimum-size seq more))
        (call-with-iterators
         (cons seq more)
         (^[ends? nexts]
           (do ([i 0   (+ i 1)])
               [(any (cut <>) ends?) (get)]
             (add! (apply proc i (map (cut <>) nexts)))))))))

(define-method map-to-with-index ((class <list-meta>) proc (seq <sequence>) . more)
  (apply map-with-index proc seq more))

(define-method for-each-with-index (proc (seq <sequence>) . more)
  (if (null? more)
    (with-iterator (seq end? next)
      (do ([i 0   (+ i 1)])
          [(end?)]
        (proc i (next))))
    (call-with-iterators
     (cons seq more)
     (^[ends? nexts]
       (do ([i 0   (+ i 1)])
           [(any (cut <>) ends?)]
         (apply proc i (map (cut <>) nexts)))))))

;; shortcut
(define-method for-each-with-index (proc (seq <list>))
  (do ([i 0   (+ i 1)]
       [seq seq (cdr seq)])
      [(null? seq)]
    (proc i (car seq))))

(define-method for-each-with-index (proc (seq <vector>))
  (do ([len (vector-length seq)]
       [i 0 (+ i 1)])
      [(= i len)]
    (proc i (vector-ref seq i))))

;; find with index ------------------------------------

(define-method find-with-index (pred (seq <sequence>))
  (with-iterator (seq end? next)
    (let loop ((i 0))
      (if (end?)
        (values #f #f)
        (let1 elt (next)
          (if (pred elt)
            (values i elt)
            (loop (+ i 1))))))))

;; shortcut
(define-method find-with-index (pred (seq <list>))
  (let loop ([i 0] [seq seq])
    (cond [(null? seq) (values #f #f)]
          [(pred (car seq)) (values i (car seq))]
          [else (loop (+ i 1) (cdr seq))])))
(define-method find-with-index (pred (seq <vector>))
  (let loop ([i 0] [len (vector-length seq)])
    (cond [(= i len) (values #f #f)]
          [(pred (vector-ref seq i)) (values i (vector-ref seq i))]
          [else (loop (+ i 1) len)])))

(define-method find-index (pred (seq <sequence>))
  (receive (i e) (find-with-index pred seq) i))

;; group-sequence ----------------------------------------------

(define-method group-sequence ((seq <sequence>)
                               :key ((:key key-proc) identity)
                                    ((:test test-proc) eqv?))
  (receive (bucket results)
      (fold2 (^[elt bucket results]
               (let1 key (key-proc elt)
                 (cond
                  [(null? bucket) (values (list key elt) results)]
                  [(test-proc key (car bucket))
                   (push! (cdr bucket) elt)
                   (values bucket results)]
                  [else
                   (values (list key elt)
                           (cons (reverse! (cdr bucket)) results))])))
             '() '() seq)
    (if (null? bucket)
      (reverse! results)
      (reverse! (cons (reverse! (cdr bucket)) results)))
    ))

;; (group-contiguous-sequence '(1 2 3 4 7 8 9 11 13 14 16))
;;  => ((1 2 3 4) (7 8 9) (11) (13 14) (16))
;; (group-contiguous-sequence '(1 2 3 4 7 8 9 11 13 14 16) :squeeze #t)
;;  => ((1 4) (7 9) (11) (13 14) (16))
(define-method group-contiguous-sequence ((seq <sequence>)
                                          :key ((:key key-proc) identity)
                                               ((:next next-proc) (cut + 1 <>))
                                               ((:test test-proc) eqv?)
                                               (squeeze #f))
  (receive (last results)
      (fold2 (^[elt last results]
               (let1 key (key-proc elt)
                 (cond
                  [(not last) (values key `((,key)))]  ; initial
                  [(test-proc key (next-proc last))
                   (if squeeze
                     (values key results)
                     (values key `((,key ,@(car results)) ,@(cdr results))))]
                  [else
                   (if squeeze
                     (let1 start (caar results)
                       (if (test-proc last start)
                         (values key `((,key) ,@results))
                         (values key `((,key) (,start ,last)
                                       ,@(cdr results)))))
                     (values key `((,key) ,@results)))])))
             #f '() seq)
    (if (null? results)
      '()
      (if squeeze
        (let1 start (caar results)
          (if (test-proc last start)
            (reverse! results)
            (reverse! `((,start ,last) ,@(cdr results)))))
        (reverse! (map reverse! results))))))

(define-method delete-neighbor-dups ((seq <sequence>)
                                     :key ((:key key-proc) identity)
                                          ((:test test-proc) eqv?)
                                          (start 0)
                                          (end #f))
  (with-builder ((class-of seq) add! get)
    (with-iterator (seq end? next)
      (dotimes [start] (next))
      (cond [(or (end?) (and end (= start end))) (get)]
            [else (let1 e (next)
                    (add! e)
                    (let loop ([ek (key-proc e)]
                               [k  (+ start 1)])
                      (if (or (end?) (and end (= k end)))
                        (get)
                        (let* ([n (next)]
                               [nk (key-proc n)])
                          (cond [(test-proc ek nk) (loop nk (+ k 1))]
                                [else (add! n) (loop nk (+ k 1))])))))]))))

;; Store result into SEQ, which must be modifiable.
;; Returns the index right after the last modified entry.
(define-method delete-neighbor-dups! ((seq <sequence>)
                                      :key ((:key key-proc) identity)
                                           ((:test test-proc) eqv?)
                                           (start 0)
                                           (end #f))
  (define mod! (modifier seq))
  (with-iterator (seq end? next)
    (dotimes [start] (next))
    (if (or (end?) (and end (= start end)))
      start
      (let1 e (next)
        (mod! seq start e)
        (let loop ([d (+ start 1)]
                   [ek (key-proc e)]
                   [k (+ start 1)]
                   [e e])
          (if (or (end?) (and end (= k end)))
            d
            (let* ([n (next)]
                   [nk (key-proc n)])
              (cond [(test-proc ek nk) (loop d nk (+ k 1) n)]
                    [else (mod! seq d n) (loop (+ d 1) nk (+ k 1) n)]))))))))

;; This can only be defined in sequences whose length can be changed.
;; NB: We can't define generic version, since there's no generic way
;; for length-changing mutation.  Each capable sequence should implement
;; the method.  Here we only provide for <list>.
(define-method delete-neighbor-dups-squeeze! ((seq <list>)
                                              :key ((:key key-proc) identity)
                                                   ((:test test-proc) eqv?)
                                                   (start 0)
                                                   (end #f))
  (let1 seq (drop* seq start)
    (if (null? seq)
      seq
      (let loop ([p seq]
                 [pk (key-proc (car seq))]
                 [k (+ start 1)]
                 [last seq])
        (if (or (not (pair? (cdr p))) (and end (= k end)))
          (begin (set-cdr! last '()) seq)
          (let* ([q (cdr p)]
                 [qk (key-proc (car q))])
            (if (test-proc pk qk)
              (loop q qk (+ k 1) last)
              (begin
                (set-cdr! last q)
                (loop q qk (+ k 1) q)))))))))

;; searching sequence -----------------------------------------------

;; Returns procedure to do one step of kmp match.  If NEEDLE's length
;; is 0, returns #f.
(define (sequence->kmp-stepper needle :key ((:test test-proc) eqv?))
  (define restarts
    (rlet1 v (make-vector (size-of needle) -1)
      (dotimes [i (- (vector-length v) 1)]
        (let loop ([k (+ (vector-ref v i) 1)])
          (if (and (> k 0)
                   (not (test-proc (ref needle i) (ref needle (- k 1)))))
            (loop (+ (vector-ref v (- k 1)) 1))
            (vector-set! v (+ i 1) k))))))
  (let* ([pat (coerce-to <vector> needle)]
         [plen-1 (- (vector-length pat) 1)])
    (and (>= plen-1 0)
         ;; Match pattern[i] with elt; returns next i and a flag of whether
         ;; match is completed or not.  If the flag is #t, i is always equal
         ;; to the plen.
         ;; or #f if there's no more pattern to check (i.e. match)
         (^[elt i]
           (let loop ([i i])
             (if (test-proc elt (vector-ref pat i))
               (values (+ i 1) (= i plen-1))
               (let1 i (vector-ref restarts i)
                 (if (= i -1) (values 0 #f) (loop i)))))))))

;; Search NEEDLE from SEQ.  Returns index if found, #f if not.
;; The name is aligned to string-contains in SRFI-13.
(define-method sequence-contains ((hay <sequence>) (needle <sequence>)
                                  :key ((:test test-proc) eqv?))
  (if-let1 stepper (sequence->kmp-stepper needle :test test-proc)
    (with-iterator [hay end? next]
      (let loop ([s 0] [i 0])
        (if (end?)
          #f
          (receive (i found) (stepper (next) i)
            (if found
              (- s i -1)
              (loop (+ s 1) i))))))
    0))

;; Search NEEDLE from LIS and split LIS right in front of found NEEDLE.
(define-method break-list-by-sequence! (lis (needle <sequence>)
                                            :key (test eqv?))
  (%break-list-1 lis needle test #f))
(define-method break-list-by-sequence (lis (needle <sequence>)
                                           :key (test eqv?))
  (%break-list-1 lis needle test #t))

(define (%break-list-1 lis needle test-proc copy?)
  (if-let1 stepper (sequence->kmp-stepper needle :test test-proc)
    (let loop ([cur lis]
               [prev #f] ; prev cell of cur
               [last #f] ; last cell before the current match
               [i 0])    ; index in needle
      (if (null? cur)
        (values lis '())
        (receive (i found) (stepper (car cur) i)
          (cond [found
                 (if last
                   (let1 head (cdr last)
                     (if copy?
                       (let loop ([p lis] [h '()] [t '()])
                         (cond [(eq? p head) (values h p)]
                               [(null? h) (let1 h (list (car p))
                                            (loop (cdr p) h h))]
                               [else (set-cdr! t (list (car p)))
                                     (loop (cdr p) h (cdr t))]))
                       (begin (set-cdr! last '())
                              (values lis head))))
                   (values '() lis))]
                [(= i 0) ; match failure - we'll start over fresh.
                 (loop (cdr cur) cur cur i)]
                [else
                 (loop (cdr cur) cur last i)]))))
    (values '() lis)))

;; prefix, suffix ------------------------------------------------

(define-method common-prefix-to ((class <class>)
                                 (a <sequence>)
                                 (b <sequence>)
                                 :key (key identity) (test eqv?))
  (with-builder (class add! get)
    (with-iterator (a a-end? a-next)
      (with-iterator (b b-end? b-next)
        (let loop ()
          (if (or (a-end?) (b-end?))
            (get)
            (let ([a1 (a-next)]
                  [b1 (b-next)])
              (if (test (key a1) (key b1))
                (begin (add! a1) (loop))
                (get)))))))))

(define-method common-prefix ((a <sequence>) (b <sequence>) . args)
  (apply common-prefix-to (class-of a) a b args))

;; TODO: suffix

;;
;; Permuter
;;

;; 'permuter' is a sequence of exact integers, [X_0 X_1 ... X_i ... X_n],
;; specifying the i-th element of the original sequence to be mapped to X_i.
;; `inverse-permuter` returns a sequence of exact integers that does the
;; inverse, that is, X_i-th index contains i.
;; Permuter must be injective.  If it is not bijective,

(define-method inverse-permuter ((permuter <sequence>) :optional fallback)
  (if (zero? (size-of permuter))
    (call-with-builder (class-of permuter) (^[add! get] (get))) ;empty
    (let1 dom-size (+ (find-max permuter) 1)
      (when (and (undefined? fallback)
                 (> dom-size (size-of permuter)))
        (error "inverse of non-bijective permuter requires fallback value:"
               permuter))
      (let1 corr (sort-by (map-with-index cons permuter) cdr)
        ($ call-with-builder (class-of permuter)
           (^[add! get]
             (let loop ([i 0] [corr corr])
               (cond [(null? corr) (get)]
                     [(and (not (null? (cdr corr)))
                           (= (cdar corr) (cdadr corr)))
                      (error "can't inverse non-injective permutation:"
                             permuter)]
                     [(eqv? i (cdar corr))
                      (add! (caar corr)) (loop (+ i 1) (cdr corr))]
                     [else
                      (add! fallback) (loop (+ i 1) corr)]))))))))

(define-method permute-to ((class <class>) (src <sequence>) (ord <sequence>)
                           . maybe-fallback)
  (let1 *ref (referencer src)
    (with-builder (class add! get :size (lazy-size-of ord))
      (with-iterator (ord end? next)
        (do ()
            [(end?) (get)]
          (add! (apply *ref src (next) maybe-fallback)))))))

(define-method permute ((src <sequence>) (ord <sequence>) . maybe-fallback)
  (apply permute-to (class-of src) src ord maybe-fallback))

(define-method permute! ((seq <sequence>) (ord <sequence>) :optional fallback)
  ;; If we know permutation is bijective, we can avoid creating intermediate
  ;; results.  But I suspect the cost of checking bijectiveness nullifies
  ;; the improvement.
  (let ([permuted (permute seq ord fallback)]
        [org-size (size-of seq)]
        [perm-size (size-of ord)])
    (when (> perm-size org-size)
      (errorf "Permutation ~s doesn't fit in the original sequence ~s"
              ord seq))
    (sequence-copy! seq 0 permuted)
    (unless (undefined? fallback)
      (sequence-fill! seq fallback perm-size))
    seq))

(define-method unpermute-to ((class <class>) (src <sequence>) (ord <sequence>)
                             :optional fallback)
  (if (undefined? fallback)
    (permute-to class src (inverse-permuter ord))
    (permute-to class src (inverse-permuter ord -1) fallback)))

(define-method unpermute ((src <sequence>) (ord <sequence>)
                          :optional fallback)
  (if (undefined? fallback)
    (permute src (inverse-permuter ord))
    (permute src (inverse-permuter ord -1) fallback)))

(define-method unpermute! ((seq <sequence>) (ord <sequence>))
  (permute! seq (inverse-permuter ord)))

;; shuffle, shuffle! ---------------------------------------------

(define-method shuffle-to ((class <class>) (seq <sequence>) . args)
  (coerce-to class (apply shuffle! (coerce-to <vector> seq) args)))

(define-method shuffle-to ((class <vector-meta>) (seq <sequence>) . args)
  (apply shuffle! (coerce-to <vector> seq) args))

(define-method shuffle ((seq <sequence>) . args)
  (apply shuffle-to (class-of seq) seq args))

(define-method shuffle ((seq <vector>) . args)
  (apply shuffle! (vector-copy seq) args))

(define-method shuffle! ((seq <sequence>) . args)
  (let* ([size (size-of seq)]
         [shuffler (make-vector size)])
    (dotimes (i size) (vector-set! shuffler i i))
    (shuffle! shuffler)
    (permute! seq shuffler)))

(define-method shuffle! ((seq <vector>) . maybe-random-source)
  (define random-integer
    (random-source-make-integers (get-optional maybe-random-source
                                               default-random-source)))
  (define (pick&swap i)
    (when (> i 1)
      (let1 k (random-integer i)
        (unless (= k (- i 1))
          (let1 t (vector-ref seq k)
            (vector-set! seq k (vector-ref seq (- i 1)))
            (vector-set! seq (- i 1) t)))
        (pick&swap (- i 1)))))
  (pick&swap (vector-length seq))
  seq)

(define-method shuffle! ((seq <string>) . args)
  ;; string-set! is super-slow, so we provide the alternative.
  ((with-module gauche.internal %string-replace-body!)
   seq (apply shuffle seq args)))
