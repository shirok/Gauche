;;;
;;; gauche.native-type - Native type handling
;;;
;;;   Copyright (c) 2011-2025  Shiro Kawai  <shiro@acm.org>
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

;; This module provides the means to define and manipulate
;; compound native types and native handles.

(define-module gauche.native-type
  (use util.match)
  (use gauche.cgen.type.parse)
  (use gauche.sequence)
  (use gauche.dictionary)
  (use gauche.threads)
  (use gauche.uvector)
  (extend gauche.typeutil)              ;access internal routines
  (export make-c-pointer-type
          make-c-opaque-pointer-type
          make-c-function-type
          make-c-array-type
          make-c-struct-type
          make-c-union-type
          c-struct/union-type-complete!
          make-c-enum-type
          c-enum-type-complete!
          default-c-enum-base-type

          c-pointer-type-pointee
          c-array-type-dimensions
          c-function-type-return-type
          c-function-type-argument-types
          c-function-type-variadic?
          c-struct/union-type-tag
          c-struct/union-type-field-names
          c-struct/union-type-field-type
          c-struct/union-type-field-offset
          c-enum-type-tag
          c-enum-type-base-type
          c-enum-type-enumerator-alist
          c-enum-value
          c-enum-symbol

          c-pointer-type?
          c-array-type?
          c-function-type?
          c-struct-type?
          c-union-type?
          c-struct/union-type?
          c-struct/union-type-complete?
          c-enum-type?
          c-aggregate-type?
          c-pointer-like-type?

          <native-tag-namespace>
          make-native-tag-namespace
          native-tag-namespace?
          native-tag-lookup
          native-tag-ref
          native-tag-declare!
          native-tag-define!

          native-handle-type
          native-handle-owner
          native-handle-belongs?
          native*
          native-aref
          native.
          native&

          make-native-handle
          make-c-array-handle
          make-c-struct-handle
          null-pointer-handle
          null-pointer-handle?

          c-int->boolean
          boolean->c-int
          c-char*->string
          c-char*->string/shared
          string->c-char*
          string->c-char*/shared
          string->c-char*!

          c-pointer-handle?
          c-function-handle?
          c-array-handle?
          c-struct-handle?
          c-union-handle?
          c-aggregate-handle?
          c-pointer-like-handle?

          cast-handle
          copy-handle-memory!

          c-pointer-diff
          c-pointer-add
          c-pointer-compare
          c-pointer=?
          c-pointer<?
          c-pointer<=?
          c-pointer>?
          c-pointer>=?
          c-memwise-compare

          native-type
          native-type->signature

          <int16-le> <int16-be>
          <uint16-le> <uint16-be>
          <int32-le> <int32-be>
          <uint32-le> <uint32-be>
          <int64-le> <int64-be>
          <uint64-le> <uint64-be>
          <float-le> <float-be>
          <double-le> <double-be>

          <native-wrapper-meta>
          <native-wrapper-mixin>
          <wrapped-c-pointer>
          <wrapped-c-array>
          <wrapped-c-struct>
          <wrapped-c-union>
          define-native-wrapper-class
          make-native-wrapper-class
          wrap-native-handle
          wrapped-handle
          ))
(select-module gauche.native-type)

(inline-stub
 (.include "gauche/priv/bytesP.h"
           "gauche/priv/typeP.h")

 (declare-stub-type <native-handle> ScmNativeHandle*)
 )

;;;
;;; Tag namespace
;;;

;; <native-tag-namespace> maintains scoped namespace of struct/union/enum
;; tags.  It can be manually managed when you define C types in FFI,
;; or automatically managed when lang.c module parses C code.
;;
;; Native type constructors don't register tags by themselves.  It can be
;; done with the following procedures,
;; KIND is one of the symbols struct, union or enum.

;; Internally, scopes are represented by a stacked map; the topmost map
;; is the innermost scope.  It's an implementation detail.
(define-class <native-tag-namespace> ()
  ((tags :init-keyword :tags)))         ;<stacked-map>

;; API
(define (make-native-tag-namespace :optional (parent #f))
  (assume-type parent (<?> <native-tag-namespace>))
  (let1 tab (make-hash-table 'eq?)
    (make <native-tag-namespace>
      :tags (if parent
              (stacked-map-stack (~ parent'tags) tab)
              (make-stacked-map tab)))))

;; API
(define (native-tag-namespace? obj) (is-a? obj <native-tag-namespace>))

;; API.  Returns #f if not found
(define (native-tag-lookup ns tag)
  (assume-type ns <native-tag-namespace>)
  (assume-type tag <symbol>)
  (dict-get (~ ns'tags) tag #f))

(define (%tag-kind type)
  (cond [(is-a? type <c-struct-type>) 'struct]
        [(is-a? type <c-union-type>) 'union]
        [else 'enum]))

(define (%check-tag-kind type kind tag)
  (unless (eq? (%tag-kind type) kind)
    (errorf "Tag ~s is used for ~s, but referred as ~a" tag type kind))
  type)

(define (%tag-type-complete? type)
  (if (is-a? type <c-enum-type>)
    (not (null? (~ type'enumerator-alist)))
    (c-struct/union-type-complete? type)))

(define (%check-tag-args ns kind tag)
  (assume-type ns <native-tag-namespace>)
  (assume (memq kind '(struct union enum))
    "Tag kind must be one of struct, union or enum, but got:" kind)
  (assume-type tag <symbol>))

;; API.  For declaration of struct/union/enum type---that is,
;; no fields/enumerators are known.  It is allowed that the same tag
;; is alredy registered with the same kind.
(define (native-tag-declare! ns kind tag)
  (%check-tag-args ns kind tag)
  (if-let1 t (stacked-map-top-get (~ ns'tags) tag #f)
    (%check-tag-kind t kind tag)
    (rlet1 t (ecase kind
               [(struct) (make-c-struct-type tag #f)]
               [(union) (make-c-union-type tag #f)]
               ;; Forward reference of enum isn't allowed in standard C,
               ;; but some compilers allow it.  We use the provisional
               ;; base type.
               [(enum) (make-c-enum-type tag (default-c-enum-base-type) '())])
      (dict-put! (~ ns'tags) tag t))))

;; API.  Lookup tag, and if not found, register one.
(define (native-tag-ref ns kind tag)
  (%check-tag-args ns kind tag)
  (if-let1 t (native-tag-lookup ns tag)
    (%check-tag-kind t kind tag)
    (native-tag-declare! ns kind tag)))

;; API.  Complete struct/union/enum type with the tag.
;; SPEC is fields/enumerators.  TYPESPEC is for base type of enum,
;; when it is not the default base type.
(define (native-tag-define! ns kind tag spec :optional (typespec #f))
  (define (make-new)
    (ecase kind
      [(struct) (make-c-struct-type tag spec)]
      [(union) (make-c-union-type tag spec)]
      [(enum) (make-c-enum-type tag typespec spec)]))
  (%check-tag-args ns kind tag)
  (assume (list? spec)
    "Field list or enumerator list required, but got:" spec)
  (if-let1 t (stacked-map-top-get (~ ns'tags) tag #f)
    (begin
      (%check-tag-kind t kind tag)
      (cond [(%tag-type-complete? t)
             ;; Redefinition is allowed only if it's the same.
             (unless (equal? t (make-new))
               (errorf "Tag ~s is already defined as ~s" tag t))
             t]
            [(eq? kind 'enum)
             (when (and typespec
                        (not (equal? typespec (c-enum-type-base-type t))))
               (errorf "Enum ~s is declared with base type ~s, but defined \
                        with ~s" tag (c-enum-type-base-type t) typespec))
             (c-enum-type-complete! t spec)]
            [else (c-struct/union-type-complete! t spec)]))
    (rlet1 t (make-new)
      (dict-put! (~ ns'tags) tag t))))

;;;
;;; Aggregate type constructors
;;;

;; precomp wraps compile-time type values with proxy-type, as they may
;; need to be computed at runtime, and such proxies can be passed to
;; make-c-pointer-type etc.  At runtime, we need to strip it.
;; Note: "Pure" placholding proxy--awaiting the real type to be assigned
;; at runrime--is marked as t == (proxy-type-ref t).  %unproxy returns
;; the such proxy type as is.
(define (%unproxy t)
  (let loop ([t t])
    (if (is-a? t <proxy-type>)
      (let1 u (proxy-type-ref t)
        (if (eq? u t) t (loop u)))
      t)))

(define (make-c-pointer-type pointee-type)
  (set! pointee-type (%unproxy pointee-type))
  (assume-type pointee-type <native-type>)
  (let* ([bare-name (regexp-replace* (symbol->string (~ pointee-type'name))
                                     #/^</ ""
                                     #/>$/ "")]
         [pointer-name #"<~|bare-name|*>"])
    (%make-c-pointer-type pointer-name pointee-type)))

;; Opaque type stands for typedef'ed type whose internals are not
;; supposed to be known for the users.  An example is FILE.
;; It is only useful to be used as a pointee of C pointer type.
;; TODO: Shall we allow optional super argument?
(define (make-c-opaque-pointer-type name :optional (c-name #f))
  (assume-type name <symbol>)
  (assume-type c-name (<?> <string>))
  (let1 opaque-type
      (%make-c-opaque-type (symbol->string name)
                           (or c-name (symbol->string name))
                           <top>)
    (make-c-pointer-type opaque-type)))

;; Argument-types are list of native types, optionally end with
;; a symbol ... for varargs.
(define (make-c-function-type return-type argument-types)
  (set! return-type (%unproxy return-type))
  (assume-type return-type <native-type>)
  (receive (arg-types variadic?)
      (if (and (pair? argument-types) (eq? (last argument-types) '...))
        (values (map %unproxy (drop-right argument-types 1)) #t)
        (values (map %unproxy argument-types) #f))
    (dolist [arg-type arg-types]
      (assume-type arg-type <native-type>))
    (%make-c-function-type
     (format "~{ ~a~}~:[~; ...~] -> ~a"
             (map (cut ~ <>'name) arg-types) variadic?
             (~ return-type'name))
     return-type arg-types variadic?)))

(define (make-c-array-type element-type dimensions)
  ;; allow single integer or '* for 1-dim array
  (define dims (if (list? dimensions) dimensions (list dimensions)))
  (set! element-type (%unproxy element-type))
  (assume-type element-type <native-type>)
  (%check-complete-type element-type "array element type")
  (let loop ([ds dims])
    (cond [(null? ds)]
          [(not (pair? ds))
           (error "Bad native array dimensions; must be a proper list, but got:"
                  dimensions)]
          [(and (eq? ds dims)
                (eq? (car ds) '*))
           (loop (cdr ds))]   ;first dimension can be *
          [(and (exact-integer? (car ds))
                (>= (car ds) 0))
           (loop (cdr ds))]
          [else
           (error "Bad native array dimensions; must be a list of nonnegative \
                   integers, or '* at the last position, but got:"
                  dimensions)]))
  (let ([name (format "~a~a" (~ element-type 'name) dims)]
        [num-elts (if (eq? (car dims) '*)
                    0                   ; unknown sized array
                    (fold * 1 dims))]
        [elt-size (~ element-type'size)])
    (%make-c-array-type name element-type
                             (* elt-size num-elts)
                             (~ element-type'alignment)
                             dims)))

(define (struct-size-roundup size alignment)
  (* alignment (quotient (+ size alignment -1) alignment)))

;; Compute the layout of struct/union fields.  Returns size, alignment,
;; bounded? and the field descriptors ((name type offset) ...).
(define (%struct/union-layout fields struct?)
  (let loop ([fs fields] [offset 0] [alignment 1] [descs '()] [bounded #t])
    (match fs
      [()
       (values (struct-size-roundup offset alignment) alignment bounded
               (reverse descs))]
      [(((? symbol? fname) ftype0) . rest)
       (define ftype (%unproxy ftype0))
       (assume-type ftype <native-type>)
       (%check-complete-type ftype #"type of field ~fname")
       (when (and (not bounded) struct?)
         (error "Struct type can have unbounded field only at the end:" fs))
       (let* ([falign (~ ftype'alignment)]
              [foffset (if struct?
                         (struct-size-roundup offset falign)
                         0)]
              [next (if struct?
                      (+ foffset (~ ftype'size))
                      (max offset (~ ftype'size)))]
              [new-align (max alignment falign)])
         (loop rest
               next
               new-align
               (cons (list fname ftype foffset) descs)
               (and bounded (~ ftype'bounded?))))]
      [_
       (error "Bad native struct fields; must be a proper list, but got:"
              fields)])))

;; FIELS can be #f for an incomplete struct/union type.  It can be completed
;; later by c-struct/union-type-complete!.
(define (make-c-struct/union-type tag fields struct?)
  (let* ([tname (if struct? "struct" "union")]
         [name (if tag
                 #"~tname ~tag"
                 #"~tname anonymous")] ;TODO: Give better name
         [class (if struct? <c-struct-type> <c-union-type>)])
    (if fields
      (receive (size alignment bounded descs)
          (%struct/union-layout fields struct?)
        (%make-c-struct/union-type class name size alignment
                                   (if bounded 1 0) tag descs))
      (begin
        (unless tag
          (errorf "Incomplete ~a type must have a tag" tname))
        (%make-c-struct/union-type class name 0 0 0 tag #f)))))

;; Complete an incomplete struct/union type in place.
(define (c-struct/union-type-complete! type fields)
  (assume-type type (</> <c-struct-type> <c-union-type>))
  (when (c-struct/union-type-complete? type)
    (errorf "~s has already been completed" type))
  (receive (size alignment bounded descs)
      (%struct/union-layout fields (is-a? type <c-struct-type>))
    (%c-struct/union-type-complete! type size alignment (if bounded 1 0) descs))
  type)

(define (make-c-struct-type tag fields)
  (make-c-struct/union-type tag fields #t))

(define (make-c-union-type tag fields)
  (make-c-struct/union-type tag fields #f))

;; Enum is tricky.  We can't extract each enumerator's value and the size
;; of enum type itself from DSO file.  We have a few options:
;;
;; - Rely on the user to mirror enumerators and base type size precisely.
;;   User can create enum type with `make-c-enum-type`.
;;   We don't need to rely on external info.  If the user's descriptoin gets
;;   out of sync with the binary, we're in trouble.
;; - Run the compiler to figure out those info.  We can be sure the values
;;   are in sync, even if the user omits some of enumerators.
;;   `define-c-enum` with stub or aot backend adopts this.
;; - Parse the header file to figure it out.  We can also be sure the enumerator
;;   values are in sync.  The base type depends on the compiler, though.
;;   We plan to implement this for `define-c-enum` with native backend.
;;

;; make-c-enum-type tag typespec (enumerator ...)
;;   enumerator : symbol | (symbol integer-value)
(define (make-c-enum-type tag typespec enumerators)
  ;; NB: We can't use <?> type constructor yet
  (assume (or (not tag) (symbol? tag))
    "c-enum tag must be a symbol or #f, but got:" tag)
  (assume (or (not typespec) (is-a? typespec <native-type>))
    "c-enum typespec must be a native-type or #f, but got:" typespec)
  (let* ([alist (%build-enum-alist enumerators)]
         [vals (map cdr alist)])
    (receive (underlying size alignment)
        (cond
         [typespec
          (unless (%native-type-integral? typespec)
            (error "c-enum typespec must be an integral native type, but got:"
                   typespec))
          (dolist [v vals]
            (unless (of-type? v typespec)
              (error "enumerator value out of range for the enum type:" v)))
          (values typespec (~ typespec'size) (~ typespec'alignment))]
         [(null? vals)
          ;; TODO: We should support incomplete declaration.
          (error "cannot determine c-enum size: give a typespec or \
                  at least one enumerator")]
         [else
          (receive (lo hi) (apply min&max vals)
            (let1 size (implicit-enum-size (%enum-bit-width lo hi))
              (values (%native-int-type-of-size size (not (negative? lo)))
                      size size)))])
      (let ([cname (cond [(and tag typespec)
                          #"enum ~tag : ~(~ typespec'c-type-name)"]
                         [tag #"enum ~tag"]
                         [else (~ underlying'c-type-name)])]
            [pname (if tag #"enum ~tag" "enum anonymous")])
        (%make-c-enum-type pname cname underlying size alignment
                           tag typespec alist)))))

;; For stub/aot FFI backend, we need to have concrete enum type _before_
;; we compile & load the generated stub.  This returns a provisional
;; enum base type.  It is updated with c-enum-type-complete!.
(define (default-c-enum-base-type)
  (%native-int-type-of-size (implicit-enum-size 32) #t))

;; Complete the provisional enum type with the actual enumerators.
;;
;; NAME, if given, identifies the enum in error messages; it is the name the
;; user knows the type by, which is more useful than the type itself.
;;
;; Since the representation was settled before the values were known, the
;; values have to fit it; otherwise the generated code would box or unbox
;; them wrongly.  We reject that rather than silently widening the type---the
;; code that assumed the narrower one is already compiled.
(define (c-enum-type-complete! type enumerators :optional (name #f))
  (assume-type type <c-enum-type>)
  (unless (null? (~ type'enumerator-alist))
    (errorf "c-enum type ~s has already been completed" (or name type)))
  (let ([alist (%build-enum-alist enumerators)]
        [base (c-enum-type-base-type type)])
    (dolist [e alist]
      (unless (of-type? (cdr e) base)
        (errorf "enumerator ~a of the enum ~a has the value ~s, which \
                 doesn't fit in ~a, the type the enum is represented by; \
                 give the enum an explicit base type that can represent it"
                (car e) (or name type) (cdr e) (~ base'name))))
    (set! (~ type'enumerator-alist) alist)
    type))

;;;
;;; Additonal native type predicates/accessors
;;;

(define-inline (c-pointer-type? type) (is-a? type <c-pointer-type>))
(define-inline (c-array-type? type) (is-a? type <c-array-type>))
(define-inline (c-function-type? type) (is-a? type <c-function-type>))
(define-inline (c-struct-type? type) (is-a? type <c-struct-type>))
(define-inline (c-union-type? type) (is-a? type <c-union-type>))
(define-inline (c-enum-type? type) (is-a? type <c-enum-type>))

(define-inline (c-struct/union-type? type)
  (or (is-a? type <c-struct-type>)
      (is-a? type <c-union-type>)))

(define (c-struct/union-type-complete? type)
  (assume-type type (</> <c-struct-type> <c-union-type>))
  (not (%c-struct/union-type-incomplete? type)))

;; An incomplete type can't be used where its size or members are needed.
(define (%check-complete-type type what)
  (when (%c-struct/union-type-incomplete? type)
    (errorf "Incomplete type ~s can't be used as ~a" type what)))

;; Fields of struct/union.  Raises an error if the type is incomplete.
(define (%struct/union-fields type)
  (%check-complete-type type "a complete type")
  (~ type'fields))

;; C types that has some structure
(define (c-aggregate-type? type)
  (or (is-a? type <c-array-type>)
      (is-a? type <c-struct-type>)
      (is-a? type <c-union-type>)))

;; C types that can be 'casted' to a poinetr
(define (c-pointer-like-type? type)
  (or (is-a? type <c-pointer-type>)
      (is-a? type <c-array-type>)
      (is-a? type <c-function-type>)))

(define-inline (c-pointer-type-pointee type)
  (assume-type type <c-pointer-type>)
  (~ type'pointee-type))

(define-inline (c-array-type-dimensions type)
  (assume-type type <c-array-type>)
  (~ type'dimensions))

(define-inline (c-function-type-return-type type)
  (assume-type type <c-function-type>)
  (~ type'return-type))

(define-inline (c-function-type-argument-types type)
  (assume-type type <c-function-type>)
  (~ type'argument-types))

(define-inline (c-function-type-variadic? type)
  (assume-type type <c-function-type>)
  (~ type'variadic?))

(define-inline (c-struct/union-type-tag type)
  (assume-type type (</> <c-struct-type> <c-union-type>))
  (~ type'tag))

(define-inline (c-struct/union-type-field-names type)
  (assume-type type (</> <c-struct-type> <c-union-type>))
  (map car (%struct/union-fields type)))

(define-inline (c-struct/union-type-field-type type field-name)
  (assume-type type (</> <c-struct-type> <c-union-type>))
  (if-let1 e (assq field-name (%struct/union-fields type))
    (cadr e)
    (errorf "~s does not have a field named ~a" type field-name)))

(define-inline (c-struct/union-type-field-offset type field-name)
  (assume-type type (</> <c-struct-type> <c-union-type>))
  (if-let1 e (assq field-name (%struct/union-fields type))
    (caddr e)
    (errorf "~s does not have a field named ~a" type field-name)))

(define-inline (c-enum-type-tag type)
  (assume-type type <c-enum-type>)
  (~ type'tag))

;; The integral native type the enum is actually represented by.  It is
;; the explicitly given type-spec (C23's enum-type-specifier) if any,
;; otherwise the one derived from the enumerator value range.  Unlike
;; type-spec, this is never #f, so it can be used whenever the enum's
;; representation is needed.
(define-inline (c-enum-type-base-type type)
  (assume-type type <c-enum-type>)
  (or (~ type'type-spec)
      (%native-int-type-of-size (~ type'size) (~ type'unsigned?))))

(define-inline (c-enum-type-enumerator-alist type)
  (assume-type type <c-enum-type>)
  (~ type'enumerator-alist))

(define-inline (c-enum-value type symbol)
  (assume-type type <c-enum-type>)
  (assume-type symbol <symbol>)
  (or (alist-ref (~ type'enumerator-alist) symbol)
      (errorf "Invalid enum symbol ~s for ~s" symbol type)))

(define-inline (c-enum-symbol type value)
  (assume-type type <c-enum-type>)
  (assume-type value <integer>)
  (or (alist-key (~ type'enumerator-alist) value)
      (errorf "Invalid enum value ~s for ~s" value type)))

;;;
;;; Endian-specified types
;;;

;; These can be used to access binary data.

(inline-stub
 (define-cfn int16swap_ref (_::ScmNativeType* ptr::void*) :static
   (let* ([v::swap_s16_t])
     (set! (ref v val) (* (cast (int16_t*) ptr)))
     (SWAP_2 v)
     (return (SCM_MAKE_INT (ref v val)))))

 (define-cfn int16swap_set (_::ScmNativeType* ptr::void* obj) ::void :static
   (let* ([v::swap_s16_t])
     (set! (ref v val) (cast int16_t (SCM_INT_VALUE obj)))
     (SWAP_2 v)
     (set! (* (cast (int16_t*) ptr)) (ref v val))))

 (define-cfn uint16swap_ref (_::ScmNativeType* ptr::void*) :static
   (let* ([v::swap_u16_t])
     (set! (ref v val) (* (cast (uint16_t*) ptr)))
     (SWAP_2 v)
     (return (SCM_MAKE_INT (ref v val)))))

 (define-cfn uint16swap_set (_::ScmNativeType* ptr::void* obj) ::void :static
   (let* ([v::swap_u16_t])
     (set! (ref v val) (cast uint16_t (SCM_INT_VALUE obj)))
     (SWAP_2 v)
     (set! (* (cast (uint16_t*) ptr)) (ref v val))))

 (define-cfn int32swap_ref (_::ScmNativeType* ptr::void*) :static
   (let* ([v::swap_s32_t])
     (set! (ref v val) (* (cast (int32_t*) ptr)))
     (SWAP_4 v)
     (return (Scm_MakeInteger (ref v val)))))

 (define-cfn int32swap_set (_::ScmNativeType* ptr::void* obj) ::void :static
   (let* ([v::swap_s32_t])
     (set! (ref v val) (cast int32_t (Scm_GetInteger32 obj)))
     (SWAP_4 v)
     (set! (* (cast (int32_t*) ptr)) (ref v val))))

 (define-cfn uint32swap_ref (_::ScmNativeType* ptr::void*) :static
   (let* ([v::swap_u32_t])
     (set! (ref v val) (* (cast (uint32_t*) ptr)))
     (SWAP_4 v)
     (return (Scm_MakeIntegerU (ref v val)))))

 (define-cfn uint32swap_set (_::ScmNativeType* ptr::void* obj) ::void :static
   (let* ([v::swap_u32_t])
     (set! (ref v val) (cast uint32_t (Scm_GetIntegerU32 obj)))
     (SWAP_4 v)
     (set! (* (cast (uint32_t*) ptr)) (ref v val))))

 (define-cfn int64swap_ref (_::ScmNativeType* ptr::void*) :static
   (let* ([v::swap_s64_t])
     (set! (ref v val) (* (cast (int64_t*) ptr)))
     (SWAP_8 v)
     (return (Scm_MakeInteger64 (ref v val)))))

 (define-cfn int64swap_set (_::ScmNativeType* ptr::void* obj) ::void :static
   (let* ([v::swap_s64_t])
     (set! (ref v val) (cast int64_t (Scm_GetInteger64 obj)))
     (SWAP_8 v)
     (set! (* (cast (int64_t*) ptr)) (ref v val))))

 (define-cfn uint64swap_ref (_::ScmNativeType* ptr::void*) :static
   (let* ([v::swap_u64_t])
     (set! (ref v val) (* (cast (uint64_t*) ptr)))
     (SWAP_8 v)
     (return (Scm_MakeIntegerU64 (ref v val)))))

 (define-cfn uint64swap_set (_::ScmNativeType* ptr::void* obj) ::void :static
   (let* ([v::swap_u64_t])
     (set! (ref v val) (cast uint64_t (Scm_GetIntegerU64 obj)))
     (SWAP_8 v)
     (set! (* (cast (uint64_t*) ptr)) (ref v val))))

 (define-cfn floatswap_ref (_::ScmNativeType* ptr::void*) :static
   (let* ([v::swap_f32_t])
     (set! (ref v val) (* (cast (float*) ptr)))
     (SWAP_4 v)
     (return (Scm_MakeFlonum (ref v val)))))

 (define-cfn floatswap_set (_::ScmNativeType* ptr::void* obj) ::void :static
   (let* ([v::swap_f32_t])
     (set! (ref v val) (cast (float) (Scm_GetDouble obj)))
     (SWAP_4 v)
     (set! (* (cast (float*) ptr)) (ref v val))))

  (define-cfn doubleswap_ref (_::ScmNativeType* ptr::void*) :static
   (let* ([v::swap_f64_t])
     (set! (ref v val) (* (cast (double*) ptr)))
     (SWAP_8 v)
     (return (Scm_MakeFlonum (ref v val)))))

 (define-cfn doubleswap_set (_::ScmNativeType* ptr::void* obj) ::void :static
   (let* ([v::swap_f64_t])
     (set! (ref v val) (Scm_GetDouble obj))
     (SWAP_8 v)
     (set! (* (cast (double*) ptr)) (ref v val))))

 (initcode
  (.if "WORDS_BIGENDIAN"
    ;; Big endian platform
    (let* ([m::ScmModule* (SCM_CURRENT_MODULE)])
      (SCM_DEFINE m "<int16-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt16Type))
                   "<int16-be>" 0 NULL NULL))
      (SCM_DEFINE m "<uint16-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint16Type))
                   "<uint16-be>" 0 NULL NULL))
      (SCM_DEFINE m "<int32-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt32Type))
                   "<int32-be>" 0 NULL NULL))
      (SCM_DEFINE m "<uint32-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint32Type))
                   "<uint32-be>" 0 NULL NULL))
      (SCM_DEFINE m "<int64-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt64Type))
                   "<int64-be>" 0 NULL NULL))
      (SCM_DEFINE m "<uint64-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint64Type))
                   "<uint64-be>" 0 NULL NULL))
      (SCM_DEFINE m "<float-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeFloatType))
                   "<float-be>" 0 NULL NULL))
      (SCM_DEFINE m "<double-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeDoubleType))
                   "<double-be>" 0 NULL NULL))

      (SCM_DEFINE m "<int16-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt16Type))
                   "<int16-le>" 0 int16swap_ref int16swap_set))
      (SCM_DEFINE m "<uint16-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint16Type))
                   "<uint16-le>" 0 uint16swap_ref uint16swap_set))
      (SCM_DEFINE m "<int32-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt32Type))
                   "<int32-le>" 0 int32swap_ref int32swap_set))
      (SCM_DEFINE m "<uint32-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint32Type))
                   "<uint32-le>" 0 uint32swap_ref uint32swap_set))
      (SCM_DEFINE m "<int64-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt64Type))
                   "<int64-le>" 0 int64swap_ref int64swap_set))
      (SCM_DEFINE m "<uint64-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint64Type))
                   "<uint64-le>" 0 uint64swap_ref uint64swap_set))
      (SCM_DEFINE m "<float-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeFloatType))
                   "<float-le>" 0 floatswap_ref floatswap_set))
      (SCM_DEFINE m "<double-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeDoubleType))
                   "<double-le>" 0 doubleswap_ref doubleswap_set))
      )
    ;; Little endian platform
    (let* ([m::ScmModule* (SCM_CURRENT_MODULE)])
      (SCM_DEFINE m "<int16-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt16Type))
                   "<int16-le>" 0 NULL NULL))
      (SCM_DEFINE m "<uint16-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint16Type))
                   "<uint16-le>" 0 NULL NULL))
      (SCM_DEFINE m "<int32-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt32Type))
                   "<int32-le>" 0 NULL NULL))
      (SCM_DEFINE m "<uint32-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint32Type))
                   "<uint32-le>" 0 NULL NULL))
      (SCM_DEFINE m "<int64-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt64Type))
                   "<int64-le>" 0 NULL NULL))
      (SCM_DEFINE m "<uint64-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint64Type))
                   "<uint64-le>" 0 NULL NULL))
      (SCM_DEFINE m "<float-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeFloatType))
                   "<float-le>" 0 NULL NULL))
      (SCM_DEFINE m "<double-le>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeDoubleType))
                   "<double-le>" 0 NULL NULL))

      (SCM_DEFINE m "<int16-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt16Type))
                   "<int16-be>" 0 int16swap_ref int16swap_set))
      (SCM_DEFINE m "<uint16-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint16Type))
                   "<uint16-be>" 0 uint16swap_ref uint16swap_set))
      (SCM_DEFINE m "<int32-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt32Type))
                   "<int32-be>" 0 int32swap_ref int32swap_set))
      (SCM_DEFINE m "<uint32-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint32Type))
                   "<uint32-be>" 0 uint32swap_ref uint32swap_set))
      (SCM_DEFINE m "<int64-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeInt64Type))
                   "<int64-be>" 0 int64swap_ref int64swap_set))
      (SCM_DEFINE m "<uint64-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeUint64Type))
                   "<uint64-be>" 0 uint64swap_ref uint64swap_set))
      (SCM_DEFINE m "<float-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeFloatType))
                   "<float-be>" 0 floatswap_ref floatswap_set))
      (SCM_DEFINE m "<double-be>"
                  (Scm__MakeNativeTypeVariant
                   (SCM_NATIVE_TYPE (Scm_NativeDoubleType))
                   "<double-be>" 0 doubleswap_ref doubleswap_set))
      )
    )))

(define %extended-native-type-table
  (let1 tab (make-hash-table 'eq?)
    (define (tname tsym)
      (string->symbol
       (regexp-replace-all* (symbol->string tsym)
                            #/[<>]/ ""
                            #/-/ "_")))
    (let-syntax ([! (syntax-rules ()
                      [(_ t ...)
                       (begin (hash-table-put! tab (tname 't) t) ...)])])
      (! <int16-le> <int16-be> <uint16-le> <uint16-be>
         <int32-le> <int32-be> <uint32-le> <uint32-be>
         <int64-le> <int64-be> <uint64-le> <uint64-be>
         <float-le> <float-be> <double-le> <double-be>))
    (^[] tab)))

;;;
;;; Native handles
;;;

(define-inline (native-handle-type handle) (~ handle'type))

;; for debugging
(define-cproc native-handle-dump (handle::<native-handle>) ::<void>
  (Scm_Printf SCM_CUROUT "Native handle @%p\n" (-> handle ptr))
  (Scm_Printf SCM_CUROUT "    type: %S\n" (-> handle type))
  (Scm_Printf SCM_CUROUT "  region: %p-%p\n"
              (-> handle region-min) (-> handle region-max))
  (Scm_Printf SCM_CUROUT "    name: %S\n" (-> handle name))
  (Scm_Printf SCM_CUROUT "   atrts: %S\n" (-> handle attrs))
  (Scm_Printf SCM_CUROUT "   flags: %16x\n" (-> handle flags))
  (Scm_Printf SCM_CUROUT "   owner: %#65.1S\n" (-> handle owner)))

(define-cproc %uvector->native-handle (uv::<uvector>
                                       handle-type::<native-type>
                                       offset::<fixnum>)
  (let* ([p::void* (SCM_UVECTOR_ELEMENTS uv)]
         [vecsize::ScmSmallInt (Scm_UVectorSizeInBytes uv)]
         [data-type::ScmNativeType* (?: (SCM_C_POINTER_TYPE_P handle-type)
                                        (-> (SCM_C_POINTER_TYPE handle-type)
                                            pointee_type)
                                        handle-type)]
         [datasize::ScmSmallInt (-> data-type size)]
         [max::void* (+ p (Scm_UVectorSizeInBytes uv))])
    (if (SCM_C_POINTER_TYPE_P handle-type)
      ;; NB: Pointer can point to zero-length array (or one element past
      ;; the last one), so offset==vecsize can happen.  Dereferencing
      ;; it triggers an error by the region boundary check.
      (unless (and (<= 0 offset) (<= offset vecsize))
        (Scm_Error "Offset %ld out of range for %S" offset uv))
      (unless (and (<= 0 offset) (<= (+ offset datasize) vecsize))
        (Scm_Error "Backing storage %S is too small for a nahdle of \
                    an aggregate type %S" uv handle-type)))
    (return
     (Scm__MakeNativeHandle (+ p offset)
                            handle-type
                            (-> handle-type name) ; temporary
                            p
                            max
                            (SCM_OBJ uv)
                            SCM_NIL
                            0))))

(define (make-native-handle type-or-signature :optional (init #f) (offset 0))
  (define type (native-type type-or-signature))
  (assume (or (c-pointer-type? type)
              (c-aggregate-type? type))
    "Type must be native pointer or aggregate type, but got:" type-or-signature)
  (assume-type init (<?> (</> <uvector> <string>))
    "Init argument must be a string or a uvector, but got:" init)
  (assume (or init (zero? offset))
    "Non-zero offset is not allowed with uvector auto allocation:" offset)
  (if (c-pointer-type? type)
    (unless init
      (%check-complete-type (c-pointer-type-pointee type)
                            "a pointee of auto-allocated handle"))
    (%check-complete-type type "a type of native handle"))
  (let1 buf (cond [(string? init)
                   ;; We include terminating NUL byte
                   (rlet1 buf (make-u8vector (+ (string-size init) 1) 0)
                     (string->u8vector! buf 0 init))]
                  [(uvector? init) init]
                  [else (make-u8vector
                         (if (c-pointer-type? type)
                           (~ (c-pointer-type-pointee type)'size)
                           (~ type'size)))])
    (%uvector->native-handle buf type offset)))

(define (make-c-array-handle element-type-or-signature dims
                             :optional (init #f) (offset 0))
  (make-native-handle (make-c-array-type (native-type element-type-or-signature)
                                         dims)
                      init offset))

(define (make-c-struct-handle type-or-signature . initargs)
  (define type (native-type type-or-signature))
  (assume-type type <c-struct-type>)
  (rlet1 s (make-native-handle type)
    (let loop ([xs initargs])
      (cond [(null? xs)]
            [(null? (cdr xs)) (error "initargs list not even" initargs)]
            [else
             (let ([selector (car xs)]
                   [value (cadr xs)])
               (unless (symbol? selector)
                 (error "initargs selector is not a symbol" selector))
               (set! (native. s selector) value))
             (loop (cddr xs))]))))

;; The handle pointing into a region originally pointed
(define-cproc make-internal-handle (base::<native-handle>
                                    offset::<fixnum>
                                    :optional (type::<native-type>? #f))
  (let* ([p::void* (+ (-> base ptr) offset)]
         [t::ScmNativeType* (?: type type (-> base type))])
    (when (and (!= (-> base region-min) NULL)
               (!= (-> base region-max) NULL)
               (not (and
                     (<= (-> base region-min) p)
                     (<=  p (-> base region-max))))) ;allows "past-end" pointer
      (Scm_Error "Offset out of range: %S %ld" base offset))
    (return
     (Scm__MakeNativeHandle p
                            t
                            (-> t name) ; temporary
                            (-> base region-min)
                            (-> base region-max)
                            (-> base owner)
                            SCM_NIL
                            0))))

;; Returns a handle of aggregate TYPE pointing to the same address as BASE,
;; whose region covers exactly TYPE's storage, [ptr, ptr+size), or unknown
;; if TYPE is unbounded.  See Scm_MakeNativeHandleSimple.
(define-cproc %make-type-bounded-handle (type::<native-type>
                                         base::<native-handle>)
  (return (Scm_MakeNativeHandleSimple (-> base ptr) (SCM_OBJ type))))

;; If this handle is created by make-native-handle with uvector as init,
;; the original uvector is returned.  Even if the handle is created with
;; offset, the rturned object is the "whole" one.
;; Returns #f if the pointer came from elsewhere.
;; Note that it may return other than uvector or #f,
;; if we ever allow handles points into other Gauche objects.
(define-cproc native-handle-owner (handle::<native-handle>)
  (let* ([r (-> handle owner)])
    (if (SCM_UNDEFINEDP r)
      (return SCM_FALSE)
      (return r))))

(define-cfn %native-handle-has-region? (h::ScmNativeHandle*) ::int
  (return (not (or (== (-> h region-min) NULL)
                   (== (-> h region-max) NULL)))))

(define-cfn %native-handle-belongs? (pointer::ScmNativeHandle*
                                     body::ScmNativeHandle*)
  ::int
  (cond
   [(not (%native-handle-has-region? body)) (return FALSE)]
   [(and (<= (-> body region-min) (-> pointer ptr))
         (<= (-> pointer ptr) (-> body region-max))) ;include one-past-end pointer
    (return TRUE)]
   [else (return FALSE)]))

(define-cproc native-handle-belongs? (pointer::<native-handle>
                                      body::<native-handle>)
  ::<boolean>
  (return (%native-handle-belongs? pointer body)))

(define-cproc native-handle-difference (a::<native-handle>
                                        b::<native-handle>)
  (cond
   [(== (-> a ptr) NULL)
    (return (?: (==  (-> b ptr) NULL) (SCM_MAKE_INT 0) SCM_FALSE))]
   [(== (-> b ptr) NULL) (return SCM_FALSE)]
   [(%native-handle-has-region? a)
    (if (%native-handle-belongs? b a)
      (return (Scm_PtrdiffToInteger (- (-> a ptr) (-> b ptr))))
      (return SCM_FALSE))]
   [(%native-handle-has-region? b)
    (if (%native-handle-belongs? a b)
      (return (Scm_PtrdiffToInteger (- (-> a ptr) (-> b ptr))))
      (return SCM_FALSE))]
   [else
    ;; If both handle don't have region info, we compare bare pointer value.
    (return (Scm_PtrdiffToInteger (- (-> a ptr) (-> b ptr))))]))

(define-cproc null-pointer-handle (:optional (type::<native-type>? #f))
  (let* ([t::ScmNativeType*
          (?: type type (SCM_NATIVE_TYPE (Scm_NativeVoidPointerType)))])
    (unless (or (SCM_C_POINTER_TYPE_P t)
                (SCM_C_ARRAY_TYPE_P t)
                (SCM_C_FUNCTION_TYPE_P t))
      (Scm_Error "Invalid type for a null pointer: %S" t))
    (return
     (Scm__MakeNativeHandle NULL
                            t
                            (-> t name)
                            NULL
                            NULL
                            SCM_FALSE
                            SCM_NIL
                            0))))

(define-cproc null-pointer-handle? (h::<native-handle>) ::<boolean>
  (return (and (or (SCM_C_POINTER_TYPE_P (-> h type))
                   (SCM_C_ARRAY_TYPE_P (-> h type)))
               (== (-> h ptr) NULL))))

(define (c-pointer-handle? obj)
  (and (is-a? obj <native-handle>)
       (is-a? (native-handle-type obj) <c-pointer-type>)))

(define (c-array-handle? obj)
  (and (is-a? obj <native-handle>)
       (is-a? (native-handle-type obj) <c-array-type>)))

(define (c-function-handle? obj)
  (and (is-a? obj <native-handle>)
       (is-a? (native-handle-type obj) <c-function-type>)))

(define (c-struct-handle? obj)
  (and (is-a? obj <native-handle>)
       (is-a? (native-handle-type obj) <c-struct-type>)))

(define (c-union-handle? obj)
  (and (is-a? obj <native-handle>)
       (is-a? (native-handle-type obj) <c-union-type>)))

(define (c-pointer-like-handle? obj)
  (and (is-a? obj <native-handle>)
       (c-pointer-like-type? (native-handle-type obj))))

(define (c-aggregate-handle? obj)
  (and (is-a? obj <native-handle>)
       (c-aggregate-type? (native-handle-type obj))))

;;
;; Casting
;;

;; We can 'cast' a pointer-like handle to a different pointer-like type,
;; or aggregate handle to a different aggregate type.
;; Arrays are both pointer-like and aggregate, so arrays can be cast
;; either to a pointer-like type or to an aggregate type.
;; Offset is a byte offset in relative to the original pointer---only to
;; be used by those who know what they're doing.
;;
;; If the destination type is not a c-pointer, and the source handle has
;; a known memory region, the region must cover the destination type's
;; size (starting at ptr+offset).

(define-syntax cast-handle
  (er-macro-transformer
   (^[f r c]
     (define (quote? x) (c (r'quote) x))
     (match f
       [(_ ((? quote?) signature) handle . opts)
        (quasirename r
          `(cast-handle-proc (native-type ',signature) ,handle ,@opts))]
       [(_ type handle . opts)
        (quasirename r
          `(cast-handle-proc ,type ,handle ,@opts))]))))

(define (cast-handle-proc type handle :optional (offset 0))
  (assume-type type <native-type>)
  (assume-type handle <native-handle>)
  (assume-type offset <fixnum>)
  (let1 htype (native-handle-type handle)
    (unless (or (and (c-pointer-like-type? htype)
                     (c-pointer-like-type? type))
                (and (c-aggregate-type? htype)
                     (c-aggregate-type? type)))
      (errorf "cast must be between pointer-like types or between aggregate \
               types, but got source of type ~s and destination of type ~s"
              htype type)))
  (%cast-handle type handle offset))

(define-cproc %cast-handle (type::<native-type>
                            handle::<native-handle>
                            offset::<fixnum>)
  (let* ([p::void* (+ (-> handle ptr) offset)])
    ;; If destination type is not a c-pointer, ensure the source handle's
    ;; known memory region (if any) covers the destination type's size.
    (when (and (not (SCM_C_POINTER_TYPE_P type))
               (!= (-> handle region-min) NULL)
               (!= (-> handle region-max) NULL))
      (let* ([dsize::ScmSmallInt (-> type size)])
        (unless (and (<= (-> handle region-min) p)
                     (<= (+ p dsize) (-> handle region-max)))
          (Scm_Error "cast destination type %S (size %ld) at offset %ld \
                      does not fit within source handle's memory region: %S"
                     (SCM_OBJ type) dsize offset (SCM_OBJ handle)))))
    (return (Scm__MakeNativeHandle p
                                   type
                                   (-> handle name)
                                   (-> handle region-min)
                                   (-> handle region-max)
                                   (-> handle owner)
                                   (-> handle attrs)
                                   (-> handle flags)))))

;; Copy memory pointed by src-handle into the memory pointed by dst-handle.
;; The source region begins at src.ptr; if size is #f, the entire region
;; from src.ptr+offset up to src's region-max is copied (src must have
;; known region bounds in that case).  If dst has known region bounds, the
;; copy must fit within them.
(define (copy-handle-memory! dst-handle src-handle
                             :optional (size #f) (offset 0))
  (assume-type dst-handle <native-handle>)
  (assume-type src-handle <native-handle>)
  (assume (or (not size)
              (and (fixnum? size) (>= size 0)))
    "size must be a nonnegative integer or #f, but got:" size)
  (assume (and (fixnum? offset) (>= offset 0))
    "offset must be a nonnegative integer, but got:" offset)
  (%pcopy! dst-handle 0 src-handle offset (or size -1)))

;;
;; Comparison
;;

(define-cproc c-pointer-compare (a::<native-handle> b::<native-handle>)
  ::<fixnum>
  (unless (or (SCM_C_POINTER_TYPE_P (-> a type))
              (SCM_C_ARRAY_TYPE_P (-> a type))
              (SCM_C_FUNCTION_TYPE_P (-> a type)))
    (Scm_Error "c-pointer, c-array, or c-function handle expeced, but got: %S"
               a))
  (unless (or (SCM_C_POINTER_TYPE_P (-> b type))
              (SCM_C_ARRAY_TYPE_P (-> b type))
              (SCM_C_FUNCTION_TYPE_P (-> b type)))
    (Scm_Error "c-pointer, c-array, or c-function handle expeced, but got: %S"
               b))
  (cond [(== (-> a ptr) (-> b ptr)) (return 0)]
        [(<  (-> a ptr) (-> b ptr)) (return -1)]
        [else                       (return 1)]))

(define (c-pointer=? a b)  (zero? (c-pointer-compare a b)))
(define (c-pointer<? a b)  (< (c-pointer-compare a b) 0))
(define (c-pointer<=? a b) (<= (c-pointer-compare a b) 0))
(define (c-pointer>? a b)  (> (c-pointer-compare a b) 0))
(define (c-pointer>=? a b) (>= (c-pointer-compare a b) 0))

;; This perform memcmp on aggregate types like u8vector-compare.  That is,
;;   - First the sizes are compared. If they differ, that's the result.
;;   - If the sizes are the same, contents are compared bytewise.
;; Two types may differ.
;; The size is taken from the handle's type (the minimum size if the type
;; is unbounded).
(define-cproc c-memwise-compare (a::<native-handle> b::<native-handle>)
  ::<fixnum>
  (unless (or (SCM_C_ARRAY_TYPE_P (-> a type))
              (SCM_C_STRUCT_TYPE_P (-> a type))
              (SCM_C_UNION_TYPE_P (-> a type)))
    (Scm_Error "c-array, c-struct, or c-union handle expected, but got: %S" a))
  (unless (or (SCM_C_ARRAY_TYPE_P (-> b type))
              (SCM_C_STRUCT_TYPE_P (-> b type))
              (SCM_C_UNION_TYPE_P (-> b type)))
    (Scm_Error "c-array, c-struct, or c-union handle expected, but got: %S" b))
  (let* ([a-size::size_t (-> a type size)]
         [b-size::size_t (-> b type size)])
    (cond [(< a-size b-size) (return -1)]
          [(> a-size b-size) (return 1)]
          [else (let* ([r::int (memcmp (-> a ptr) (-> b ptr) a-size)])
                  (cond [(< r 0) (return -1)]
                        [(> r 0) (return 1)]
                        [else (return 0)]))])))

(define-method object-equal? ((a <native-handle>) (b <native-handle>))
  (cond
   [(c-pointer-handle? a)
    (and (c-pointer-handle? b) (zero? (c-pointer-compare a b)))]
   [(c-function-handle? a)
    (and (c-function-handle? b) (zero? (c-pointer-compare a b)))]
   [(c-array-handle? a)
    (and (c-array-handle? b) (zero? (c-memwise-compare a b)))]
   [(c-struct-handle? a)
    (and (c-struct-handle? b) (zero? (c-memwise-compare a b)))]
   [(c-union-handle? a)
    (and (c-union-handle? b) (zero? (c-memwise-compare a b)))]
   [else #f]))

;;;
;;; Pointer arithmetic
;;;

;; Obtain the pointer pointed by the pointer-like handle.
(define-cfn get-handle-pointer (handle::ScmNativeHandle*) ::void* :static
  (let* ([type::ScmNativeType* (-> handle type)])
    (unless (or (SCM_C_POINTER_TYPE_P type)
                (SCM_C_ARRAY_TYPE_P type)
                (SCM_C_FUNCTION_TYPE_P type))
      (Scm_Error "c-pointer-like type handle is expected, but got: %S" handle))
    (return (-> handle ptr))))

;; c-array -> c-pointer
;; c-function -> c-pointer to function
;; we assume type is c-pointer-like type.
(define (%c-pointer-equiv-type type)
  (cond [(c-array-type? type)
         (make-c-pointer-type (%array-dereference-type type '(0)))]
        [(c-function-type? type) (make-c-pointer-type type)]
        [else type]))

(define-cproc %c-pointer-diff (handle1::<native-handle>
                               handle2::<native-handle>
                               etype::<native-type>) ; pointed element type
  ::<fixnum>
  (let* ([p1::void* (get-handle-pointer handle1)]
         [p2::void* (get-handle-pointer handle2)]
         [size::ScmSmallInt (-> etype size)])
    (return (/ (- p1 p2) size))))

(define (c-pointer-diff handle1 handle2)
  (assume-type handle1 <native-handle>)
  (assume-type handle2 <native-handle>)
  (let* ([t1 (%c-pointer-equiv-type (native-handle-type handle1))]
         [t2 (%c-pointer-equiv-type (native-handle-type handle2))])
    (unless (equal? t1 t2)
      (errorf "Cannot take diff of handles of different pointer types: ~s ~s"
              handle1 handle2))
    (%c-pointer-diff handle1 handle2 (c-pointer-type-pointee t1))))

(define (c-pointer-add handle offset)
  (assume handle c-pointer-handle?)
  (native& (native-aref handle offset)))

;;;
;;; Low-level accessor/modifier
;;;

;; Access handle's ptr + offset
(define-cproc %pref (element-type::<native-type>
                     handle::<native-handle>
                     offset::<fixnum>)
  (let* ([p::void* (+ (-> handle ptr) offset)]
         [c-ref::(.function (t::ScmNativeType* p::void*)::ScmObj *)
                 (-> element-type c-ref)])
    (when (or (== (-> handle ptr) NULL) (== p NULL))
      (Scm_Error "Attempt to dereference NULL pointer: %S" handle))
    (when (== c-ref NULL)
      (Scm_Error "Cannot dereference type %S" element-type))
    (when (and (!= (-> handle region-max) NULL)
               (== offset 0)
               (> (+ (-> handle ptr) (-> element-type size))
                  (-> handle region-max)))
      ;; We allow a pointer points right past the end of array.
      ;; They are valid for pointer arithmetic, but cannot be dereferenced.
      ;; We distinguish it from offset-out-of-bound error.
      (Scm_Error "Past-end pointer cannot be dereferenced: %S" handle))
    (when (and (!= (-> handle region-max) NULL)
               (!= (-> handle region-min) NULL)
               (not (and (<= (-> handle region-min) p)
                         (<  p (-> handle region-max)))))
      (Scm_Error "Offset out of range: %ld" offset))
    (return (c-ref element-type p))))

;; Unified set: set handle's ptr + offset = val
(define-cproc %pset! (element-type::<native-type>
                      handle::<native-handle>
                      offset::<fixnum>
                      val)
  ::<void>
  (let* ([p::void* (+ (-> handle ptr) offset)]
         [c-of-type::(.function (t::ScmNativeType* v::ScmObj)::int *)
                     (-> element-type c-of-type)]
         [c-set::(.function (t::ScmNativeType*  p::void* v::ScmObj)::void *)
                 (-> element-type c-set)])
    (when (or (== (-> handle ptr) NULL) (== p NULL))
      (Scm_Error "Attempt to set via NULL pointer: %S" handle))
    (unless (c-of-type element-type val)
      (Scm_Error "Invalid object to set to %S (%S): %S"
                 handle element-type val))
    (when (== c-set NULL)
      (Scm_Error "Cannot set value of type %S" element-type))
    (when (and (!= (-> handle region-max) NULL)
               (== offset 0)
               (== (-> handle ptr) (-> handle region-max)))
      ;; We allow a pointer points right past the end of array.
      ;; They are valid for pointer arithmetic, but cannot be dereferenced.
      ;; We distinguish it from offset-out-of-bound error.
      (Scm_Error "Past-end pointer cannot be used for setting: %S" handle))
    (when (and (!= (-> handle region-max) NULL)
               (!= (-> handle region-min) NULL)
               (not (and (<= (-> handle region-min) p)
                         (<  p (-> handle region-max)))))
      (Scm_Error "Offset out of range: %ld" offset))
    (c-set element-type p val)))

;; Verbatim memcpy of `size` bytes from src.ptr+src-offset into
;; dst.ptr+dst-offset, with bounds validation against both handles' regions
;; when known.  If size is -1, the size is derived from size of src's type,
;; minus offset.
(define-cproc %pcopy! (dst::<native-handle>
                       dst-offset::<fixnum>
                       src::<native-handle>
                       src-offset::<fixnum>
                       size::<fixnum>)
  ::<void>
  (when (== (-> dst ptr) NULL)
    (Scm_Error "Attempt to copy into NULL pointer: %S" dst))
  (when (== (-> src ptr) NULL)
    (Scm_Error "Attempt to copy from NULL pointer: %S" src))
  (when (< size -1)
    (Scm_Error "Invalid size: %ld" size))
  (let* ([dst-ptr::void* (+ (-> dst ptr) dst-offset)]
         [src-ptr::void* (+ (-> src ptr) src-offset)]
         [src-region-known?::int
          (and (!= (-> src region-min) NULL)
               (!= (-> src region-max) NULL))]
         [dst-region-known?::int
          (and (!= (-> dst region-min) NULL)
               (!= (-> dst region-max) NULL))]
         [actual-size::ScmSmallInt size])
    ;; Derive size from src region when -1 is given.
    (when (< actual-size 0)
      (set! actual-size (- (-> (-> src type) size) src-offset))
      (when (< actual-size 0)
        (Scm_Error "src-offset %ld is too large for source type size: %S"
                   src-offset src)))
    ;; Validate source region when known.
    (when (and src-region-known?
               (not (and (<= (-> src region-min) src-ptr)
                         (<= (+ src-ptr actual-size)
                             (-> src region-max)))))
      (Scm_Error "src-offset %ld + size %ld out of range for %S"
                 src-offset actual-size src))
    ;; Validate destination region when known.
    (when (and dst-region-known?
               (not (and (<= (-> dst region-min) dst-ptr)
                         (<= (+ dst-ptr actual-size)
                             (-> dst region-max)))))
      (Scm_Error "dst-offset %ld + size %ld out of range for %S"
                 dst-offset actual-size dst))
    (memcpy dst-ptr src-ptr actual-size)))

;; SELECTOR is a field name, a list of indices, or #f for the pointee.
;; It is only used in the error message.
(define (%handle-ref type handle offset selector)
  (cond
   [(c-aggregate-type? type)
    ;; This doesn't access the memory, so we need to reject NULL explicitly.
    (when (null-pointer-handle? handle)
      (error "Attempt to dereference NULL pointer:" handle))
    (make-internal-handle handle offset type)]
   [(eq? type <c-string>)
    ;; <c-string> can't represent NULL.  We read it as <c-string?>, so that
    ;; we can tell which value is NULL.
    (or (%pref <c-string?> handle offset)
        (errorf "~a of type ~a is NULL (use c-string? if NULL is valid): ~s"
                (cond [(symbol? selector) (format "Field ~s" selector)]
                      [(pair? selector) (format "Element ~s" selector)]
                      [else "Pointee"])
                (~ type'name) handle))]
   [else (%pref type handle offset)]))

(define (%handle-set! type handle offset val)
  (cond
   [(c-aggregate-type? type)
    ;; Verbatim copy of the aggregate value.  val must be a native handle
    ;; whose type matches the destination type.
    (unless (is-a? val <native-handle>)
      (errorf "A native handle of type ~s is required to set into ~s, \
               but got: ~s"
              type handle val))
    (unless (equal? type (native-handle-type val))
      (errorf "Type mismatch: can't set a value of type ~s into a field \
               of type ~s"
              (native-handle-type val) type))
    (%pcopy! handle offset val 0 (~ type'size))]
   [else
    (%pset! type handle offset val)]))

(define (c-struct-field type selector)
  (assume-type type (</> <c-struct-type> <c-union-type>))
  (assume-type selector <symbol>)
  (if-let1 field (assq selector (%struct/union-fields type))
    field
    (errorf "Unknown native struct field ~s for ~s" selector type)))

;; Returns a byte offset
(define (native-type-offset type selector)
  (assume-type type <native-type>)
  (typecase type
    [<c-pointer-type>
     ;; Selector is a single element index, passed as a one-element list.
     (match selector
       [((? fixnum? i))
        (%check-complete-type (~ type'pointee-type) "a pointee")
        (* i (~ type'pointee-type'size))]
       [_
        (error "Pointer dereference requires a single integer index, but got:"
               selector)])]
    [<c-array-type>
     (unless (every (every-pred fixnum? (complement negative?)) selector)
       (error "Invalid native array selector:" selector))
     (let* ([etype (~ type'element-type)]
            [dims (~ type'dimensions)]
            [sels (cond
                   [(length<? selector dims)
                    ;; Arrays can be dereferenced with partial index, e.g.
                    ;; array int a[2][3][4] can be dereferenced as
                    ;; a[2][3], returning int [4].  Offset is computed
                    ;; by setting unspecified index to zero.
                    (append selector
                            (make-list (- (length dims) (length selector)) 0))]
                   [(length=? selector dims) selector]
                   [else
                    (errorf "Native array selector ~s doesn't match the \
                            dimensions ~s"
                            selector dims)])])
       (let loop ([ds (reverse dims)]
                  [ss (reverse sels)]
                  [step 1]
                  [i 0])
         (cond [(null? ds) (* i (~ etype'size))]
               [(eq? (car ds) '*) ; this can only appear in the 1st dim
                (* (+ (* (car ss) step) i) (~ etype'size))]
               [(< (car ss) (car ds))
                (loop (cdr ds) (cdr ss) (* step (car ds))
                      (+ (* (car ss) step) i))]
               [else
                (error "Native array selector is out of range:" selector)])))]
    [(</> <c-struct-type> <c-union-type>)
     (caddr (c-struct-field type selector))]
    [else
     (error "Unsupported native aggregate type:" type)]))

;; Returns an array type if selector does not specify a single element
;; in the array.
(define (%array-dereference-type atype selector)
  (let1 etype (~ atype'element-type)
    (let loop ([dims (~ atype'dimensions)]
               [sels selector])
      (if (null? sels)
        (if (not (null? dims))
          (make-c-array-type etype dims)
          etype)
        (loop (cdr dims) (cdr sels))))))

;; Common routine to allow type override.
(define (%handle-type handle type-override)
  (or type-override
      (~ handle'type)
      (error "Can't dereference a pointer with unknown type:" handle)))

;;;
;;;  Public accessor/modifier
;;;

;; Pointer dereference
(define (native* handle :optional (type #f))
  (assume-type handle <native-handle>)
  (let1 t (%handle-type handle type)
    (assume-type t <c-pointer-type>
      "Attempt to dereference non-pointer type:" (cons handle t))
    (let1 pt (~ t'pointee-type)
      (%check-complete-type pt "a pointee")
      (when (null-pointer-handle? handle)
        (error "Attempt to dereference NULL pointer:" handle))
      ;; NB: We 'shortcut' pointer-to-aggregate handles; both
      ;; pointer-to-aggregaete and reference-to-aggregate handles have
      ;; ptr point to the aggregate, and only the type differs.
      ;; So, dereferencing pointer-to-aggregaete handle returns
      ;; the same ptr handle with reference-to-aggregate type.
      (if (c-aggregate-type? pt)
        (%cast-handle pt handle 0)
        (%handle-ref pt handle 0 #f)))))

(define (%native*-set! handle type val)
  (assume-type handle <native-handle>)
  (let* ([t (%handle-type handle type)])
    (assume-type t <c-pointer-type>)
    (%check-complete-type (~ t'pointee-type) "a pointee")
    (%handle-set! (~ t'pointee-type) handle 0 val)))
(set! (setter native*)
      (case-lambda
        [(handle type val) (%native*-set! handle type val)]
        [(handle val) (%native*-set! handle #f val)]))

;; Array reference
;; (Pointer reference with offset, e.g. *(p+i), can be handled with this, too)
(define (native-aref handle . indices)
  (assume-type handle <native-handle>)
  (assume-type indices (<List> <fixnum> 1))
  (let* ([t (%handle-type handle #f)]
         [offset (native-type-offset t indices)])
    (etypecase t
      [<c-array-type>
       (%handle-ref (%array-dereference-type t indices) handle offset indices)]
      [<c-pointer-type>
       (%handle-ref (~ t 'pointee-type) handle offset indices)])))

(define (%native-aref-set! handle indices val)
  (assume-type handle <native-handle>)
  (assume-type indices (<List> <fixnum> 1))
  (let* ([t (%handle-type handle #f)]
         [offset (native-type-offset t indices)])
    (etypecase t
      [<c-array-type>
       (%handle-set! (%array-dereference-type t indices) handle offset val)]
      [<c-pointer-type>
       (%handle-set! (~ t'pointee-type) handle offset val)])))
(set! (setter native-aref)
      (^[handle . args]
        (when (null? args)
          (error "native-aref setter requires at least one index and a value"))
        (%native-aref-set! handle (drop-right args 1) (last args))))

;; Struct/union direct field access
(define native.
  (case-lambda
    [(handle slot)
     (define (bad)
       (error "native. requires a handle of struct/union or pointer to \
            struct/union, but got" handle))
     (assume-type handle <native-handle>)
     (assume-type slot <symbol>)
     (let* ([t (native-handle-type handle)])
       (typecase t
         [(</> <c-struct-type> <c-union-type>)
          (let* ([field (c-struct-field t slot)]
                 [ctype (cadr field)]
                 [offset (caddr field)])
            (%handle-ref ctype handle offset slot))]
         [<c-pointer-type>
          (let* ([pt (~ t'pointee-type)])
            (unless (of-type? pt (</> <c-struct-type> <c-union-type>)) (bad))
            (let* ([field (c-struct-field pt slot)]
                   [ctype (cadr field)]
                   [offset (caddr field)])
              (%handle-ref ctype handle offset slot)))]
         [else (bad)]))]
    [(handle slot . more-slots)
     (apply native. (native. handle slot) more-slots)]))

(define %native.-set!
  (case-lambda
    [(handle slot val)
     (define (bad)
       (error "(setter native.) requires a handle of struct/union or pointer to \
            struct/union, but got" handle))
     (assume-type handle <native-handle>)
     (assume-type slot <symbol>)
     (let* ([t (native-handle-type handle)])
       (typecase t
         [(</> <c-struct-type> <c-union-type>)
          (let* ([field (c-struct-field t slot)]
                 [ctype (cadr field)]
                 [offset (caddr field)])
            (%handle-set! ctype handle offset val))]
         [<c-pointer-type>
          (let* ([pt (~ t'pointee-type)])
            (unless (of-type? pt (</> <c-struct-type> <c-union-type>)) (bad))
            (let* ([field (c-struct-field pt slot)]
                   [ctype (cadr field)]
                   [offset (caddr field)])
              (%handle-set! ctype handle offset val)))]
         [else (bad)]))]
    [(handle slot slot2 . rest)
     (apply %native.-set! (native. handle slot) slot2 rest)]))
(set! (setter native.) %native.-set!)

;; Take an address of struct/union member or array element
(define (native& handle :optional (selector #f))
  (define (struct-field& type)
    (assume-type selector <symbol>
      "native& on c-struct or c-union requires a symbol selector, but got;"
      selector)
    (let ([off (native-type-offset type selector)]
          [etype (c-struct/union-type-field-type type selector)])
      (make-internal-handle handle off (make-c-pointer-type etype))))
  (define (array& type)
    (assume-type selector (</> <fixnum> (<List> <fixnum>))
      "native& on c-struct or c-union requires a symbol selector, but got;"
      selector)
    (let ([off (native-type-offset type (if (list? selector)
                                          selector
                                          (list selector)))])
      (make-internal-handle handle off
                            (make-c-pointer-type (~ type'element-type)))))

  (define (bad)
    (error "native& requires aggregate type handle, or \
            a pointer handle to aggregate type, but got:"
           handle))
  (assume-type handle <native-handle>)
  (let1 type (~ handle'type)
    (typecase type
      [(</> <c-struct-type> <c-union-type>)
       (if selector
         (struct-field& type)
         (make-internal-handle handle 0 (make-c-pointer-type type)))]
      [<c-array-type>
       (if selector
         (array& type)
         (make-internal-handle handle 0 (make-c-pointer-type type)))]
      [<c-pointer-type>
       (if selector
         ;; We let native& handle both &(foo.field) and &(foo->field)
         (typecase (c-pointer-type-pointee type)
           [(</> <c-struct-type> <c-union-type>) => struct-field&]
           [<c-array-type> => array&]
           [else (bad)])
         (error "native& on c-pointer type needs a selector:" handle))]
      [else (bad)])))

;; handle can be c-pointer handle or c-array handle.  For the latter, it is
;; cast to the pointer handle, like C.
(define (c-pointer-add handle element-offset)
  (assume-type handle <native-handle>)
  (let1 t (~ handle'type)
    (etypecase t
      [<c-pointer-type>
       (let1 pt (~ t'pointee-type)
         (%check-complete-type pt "a pointee")
         (make-internal-handle handle
                               (* element-offset (~ pt'size))
                               (~ handle'type)))]
      [<c-array-type>
       (let* ([et (~ t'element-type)]
              [dims (~ t'dimensions)]
              [pt (if (length=? dims 1)
                    (make-c-pointer-type et)
                    (make-c-pointer-type (make-c-array-type et (cdr dims))))])
         (c-pointer-add (cast-handle pt handle) element-offset))])))

;;;
;;; Convenience converters
;;;

(define (c-int->boolean value) (not (zero? value)))
(define (boolean->c-int value) (if value 1 0))

;; "Octet type", which can be interpreted as a character of a string.
(define-cfn octet-native-type? (t::ScmNativeType*) ::_Bool :static
  (return (or (SCM_EQ (SCM_OBJ t) (Scm_NativeCCharType))
              (SCM_EQ (SCM_OBJ t) (Scm_NativeInt8Type))
              (SCM_EQ (SCM_OBJ t) (Scm_NativeUint8Type)))))

;; size: >= 0 for explicit size
;;       == -1 for NUL-terminated string
;;       == -2 for array size
(define-cfn handle->string (handle::ScmNativeHandle*
                            size::ScmSmallInt
                            shared?::_Bool)
  :static
  (let* ([t::ScmNativeType* (-> handle type)]
         [size-explicit?::_Bool (>= size 0)])
    (cond [(SCM_C_POINTER_TYPE_P t)
           (let* ([pt::ScmNativeType* (-> (SCM_C_POINTER_TYPE t) pointee_type)])
             (unless (octet-native-type? pt)
               (goto bad))
             (when (== size -2)
               (goto bad)))]
          [(SCM_C_ARRAY_TYPE_P t)
           (let* ([et::ScmNativeType* (-> (SCM_C_ARRAY_TYPE t) element_type)])
             (unless (and (== 1 (Scm_Length (-> (SCM_C_ARRAY_TYPE t) dimensions)))
                          (octet-native-type? et))
               (goto bad))
             (let* ([dim (SCM_CAR (-> (SCM_C_ARRAY_TYPE t) dimensions))])
               (cond
                [(== size -1)
                 (when (SCM_INTP dim)
                   (set! size (SCM_INT_VALUE dim)))] ;implcit bound
                [(== size -2)
                 (unless (SCM_INTP dim) (goto bad))
                 (set! size (SCM_INT_VALUE dim))
                 (set! size-explicit? TRUE)]
                [else
                 (when (and (SCM_INTP dim)
                            (< (SCM_INT_VALUE dim) size))
                   (Scm_Error "Given size %ld exceeds array size of %S"
                              size handle))])))]
          [else (goto bad)])
    (when (== (-> handle ptr) NULL)
      (return SCM_FALSE))
    (return (Scm_MakeString (-> handle ptr) size -1
                            (logior (?: shared?
                                        SCM_STRING_IMMUTABLE
                                        SCM_STRING_COPYING)
                                    (?: size-explicit?
                                        0
                                        SCM_STRING_LIMIT_SIZE))))
    (label bad)
    (Scm_Error "Can't convert to string from handle: %S"  handle)))

;; size can be a fixnum, #f for NUL-terminated string, #t to use
;; array size.
(define-cproc c-char*->string/shared (handle::<native-handle>
                                      :optional (size #f))
  (let* ([csize::ScmSmallInt 0])
    (cond [(SCM_FALSEP size) (set! csize -1)]
          [(SCM_EQ size SCM_TRUE) (set! csize -2)]
          [(SCM_INTP size) (set! csize (SCM_INT_VALUE size))]
          [else (SCM_TYPE_ERROR size "fixnum or boolean")])
    (return (handle->string handle csize TRUE))))

(define-cproc c-char*->string (handle::<native-handle>
                               :optional (size #f))
  (let* ([csize::ScmSmallInt 0])
    (cond [(SCM_FALSEP size) (set! csize -1)]
          [(SCM_EQ size SCM_TRUE) (set! csize -2)]
          [(SCM_INTP size) (set! csize (SCM_INT_VALUE size))]
          [else (SCM_TYPE_ERROR size "fixnum or boolean")])
    (return (handle->string handle csize FALSE))))

(define-cproc %string->c-char*/shared (str::<string> type::<native-type>)
  (let* ([size::ScmSmallInt 0]
         [p::(const char *) (Scm_GetStringContent str (& size) NULL NULL)])
    (return
     (Scm__MakeNativeHandle (cast void* p)
                            type
                            (-> type name)
                            (cast void* p)
                            (cast void* (+ p size 1)) ; including terminating NUL
                            SCM_FALSE
                            SCM_NIL
                            0))))

(define (string->c-char*/shared str :optional (type #f))
  (assume-type str <string>)
  (assume-type type (<?> <native-type>))
  ($ %string->c-char*/shared str
     (or type
         (make-c-array-type <c-char> `(,(+ 1 (string-size str)))))))

(define-cproc string->c-char*! (dst-handle::<native-handle>
                                str::<string>)
  ::<void>
  (let* ([t::ScmNativeType* (-> dst-handle type)]
         [size::ScmSmallInt 0]
         [src::(const char *) (Scm_GetStringContent str (& size) NULL NULL)]
         [required::ScmSmallInt (+ size 1)] ;including the terminating NUL
         [limit::ScmSmallInt 0]
         [limit-known?::_Bool FALSE])
    (when (== (-> dst-handle ptr) NULL)
      (Scm_Error "Attempt to store a string into NULL pointer: %S"
                 (SCM_OBJ dst-handle)))
    ;; Type check.  An array of a known dimension also bounds the destination.
    (cond
     [(SCM_C_POINTER_TYPE_P t)
      (unless (octet-native-type? (-> (SCM_C_POINTER_TYPE t) pointee_type))
        (goto bad))]
     [(SCM_C_ARRAY_TYPE_P t)
      (let* ([ca::ScmCArrayType* (SCM_C_ARRAY_TYPE t)])
        (unless (and (== 1 (Scm_Length (-> ca dimensions)))
                     (octet-native-type? (-> ca element_type)))
          (goto bad))
        (let* ([dim (SCM_CAR (-> ca dimensions))])
          (when (SCM_INTP dim)
            (set! limit (SCM_INT_VALUE dim))
            (set! limit-known? TRUE))))]
     [else (goto bad)])
    ;; Boundary check, if possible.
    (when (and (!= (-> dst-handle region-min) NULL)
               (!= (-> dst-handle region-max) NULL))
      (let* ([room::ScmSmallInt
              (cast ScmSmallInt
                    (- (cast (const char*) (-> dst-handle region-max))
                       (cast (const char*) (-> dst-handle ptr))))])
        (when (or (not limit-known?) (< room limit))
          (set! limit room)
          (set! limit-known? TRUE))))
    (when (and limit-known? (> required limit))
      (Scm_Error "Can't store %ld octets into %S, which only has room \
                  for %ld octets"
                 required (SCM_OBJ dst-handle) (?: (> limit 0) limit 0)))
    (let* ([dst::char* (cast char* (-> dst-handle ptr))])
      (memcpy dst src size)
      (set! (aref dst size) 0))         ;terminating NUL
    (return)
    (label bad)
    (Scm_Error "Can't store a string into handle of type %S: %S"
               (SCM_OBJ (-> dst-handle type)) (SCM_OBJ dst-handle))))

(define (string->c-char* str :optional (allocator #f))
  (assume-type str <string>)
  (assume-type allocator (<?> (<^> <integer> -> <native-type>)))
  (let* ([size (+ (string-size str) 1)]
         [buf (if allocator
                (allocator size)
                (make-c-array-handle <c-char> size))])
    (string->c-char*! buf str)
    buf))

;;;
;;;  Convert type signatures to native-type instance
;;;

;; Check if a symbol name ends with '*', indicating a pointer type.
;; Returns (base-symbol . depth) or #f.
(define (%pointer-type-decompose sym)
  (and-let1 m (#/^([^*]*)(\*+)$/ (symbol->string sym))
    `(,(string->symbol (m 1)) . ,(string-length (m 2)))))

;; Normalize a list of symbols representing a C type, e.g. (char *),
;; (char const*), (int **), (int* *).  Strip 'const' and concatenate
;; the remaining parts into a single symbol.
(define (%normalize-c-type-list syms)
  (match syms
    [((or 'signed 'unsigned) . rest)
     `(,(car syms) ,(%normalize-c-type-list rest))]
    [('const . rest)
     (%normalize-c-type-list rest)]
    [_
     ($ string->symbol $ apply string-append
        (filter-map (^s (rxmatch-case (symbol->string s)
                          [#/^const(\**)$/ (#f ptrs) ptrs]
                          [else => values]))
                    syms))]))

;; Wrap a native type in N layers of pointer type.
(define (%wrap-pointer-type base-type depth)
  (let loop ([t base-type] [d depth])
    (if (= d 0)
      t
      (loop (make-c-pointer-type t) (- d 1)))))

;; Parse a struct/union field spec.
(define (%parse-field-specs specs ns)
  (map (^e (match-let1 (member ':: type) e
             (if type
               (list member (native-type type ns))
               (error "missing type for field:" member))))
       (cgen-canonical-typed-var-list specs #f)))

;; Handle signed/unsigned qualifier
(define (%attach-signedness natype signedness)
  (define (%s orig-type signed-type unsigned-type)
    (and (eqv? natype orig-type)
         (ecase signedness
           [(signed) signed-type]
           [(unsigned) unsigned-type])))
  (cond
   [(not signedness) natype]
   [(and (%native-type-integral? natype)
         (or (%s <c-char> <int8> <uint8>) ; map signed/unsigned char to [u]int8
             (%s <short> <short> <ushort>)
             (%s <ushort> <short> <ushort>)
             (%s <int> <int> <uint>)
             (%s <uint> <int> <uint>)
             (%s <long> <long> <ulong>)
             (%s <ulong> <long> <ulong>)
             (%s <longlong> <longlong> <ulonglong>)
             (%s <ulonglong> <longlong> <ulonglong>)
             (%s <int8> <int8> <uint8>)
             (%s <uint8> <int8> <uint8>)
             (%s <int16> <int16> <uint16>)
             (%s <uint16> <int16> <uint16>)
             (%s <int32> <int32> <uint32>)
             (%s <uint32> <int32> <uint32>)
             (%s <int64> <int64> <uint64>)
             (%s <uint64> <int64> <uint64>)
             (%s <size_t> <ssize_t> <size_t>)
             (%s <ssize_t> <ssize_t> <size_t>)
             (%s <int16-be> <int16-be> <uint16-be>)
             (%s <uint16-be> <int16-be> <uint16-be>)
             (%s <int32-be> <int32-be> <uint32-be>)
             (%s <uint32-be> <int32-be> <uint32-be>)
             (%s <int64-be> <int64-be> <uint64-be>)
             (%s <uint64-be> <int64-be> <uint64-be>)
             (%s <int16-le> <int16-le> <uint16-le>)
             (%s <uint16-le> <int16-le> <uint16-le>)
             (%s <int32-le> <int32-le> <uint32-le>)
             (%s <uint32-le> <int32-le> <uint32-le>)
             (%s <int64-le> <int64-le> <uint64-le>)
             (%s <uint64-le> <int64-le> <uint64-le>)))
    ;; let unrecognized base type case handled by else clause
    ]
   [(c-pointer-type? natype)
    (make-c-pointer-type (%attach-signedness (c-pointer-type-pointee natype)
                                             signedness))]
   [else (errorf "~a can't be attached to ~s" signedness natype)]))

;; (native-type signature) => <native-type> instance
;;
;; Parse a type signature (using cise conventions) and return the
;; corresponding native type.
;;
;; Examples:
;;   (native-type int)                   => <int>
;;   (native-type int*)                  => (make-c-pointer-type <int>)
;;   (native-type char**)               => (make-c-pointer-type (make-c-pointer-type <int8>))
;;   (native-type (.array int (3)))     => (make-c-array-type <int> '(3))
;;   (native-type (.array char (2 3)))  => (make-c-array-type <int8> '(2 3))
;;   (native-type (.struct foo (a::int b::double)))
;;     => (make-c-struct-type 'foo `((a ,<c-int>) (b ,<double>)))
;;   (native-type (.struct foo ((a::(.array char (8))))))
;;     => (make-c-struct-type 'foo `((a ,(make-c-array-type <int8> '(8)))))
;;   (native-type (.union u1 (a::int b::float)))
;;     => (make-c-union-type 'u1 `((a ,<c-int>) (b ,<float>)))
;;   (native-type (.function (int int) double))
;;     => (make-c-function-type <c-double> `(,<int> ,<int>))
;;   (native-type (.function (int char* ...) void))
;;     => (make-c-function-type <void> `(,<int> ,(make-c-pointer-type <int8>) ...))
;;   (native-type (.enum color (red green blue)))
;;     => (make-c-enum-type 'color #f '(red green blue))
;;   (native-type (.enum flag : uint8 (a (b 4) c)))
;;     => (make-c-enum-type 'flag <uint8> '(a (b 4) c))
;;
;; Parse the part following '.enum: [tag] [: signature] (enumerator ...)
(define (%parse-enum-spec rest ns)
  (match rest
    [(enumerators)
     (values #f #f enumerators)]
    [(': sig enumerators)
     (values #f (native-type sig ns) enumerators)]
    [((? symbol? tag) enumerators)
     (values tag #f enumerators)]
    [((? symbol? tag) ': sig enumerators)
     (values tag (native-type sig ns) enumerators)]
    [_ (error "Invalid .enum signature:" (cons '.enum rest))]))

;; A deferred proxy type can appear in type signature if the code is
;; precompiled.  This unwraps such proxies at runtime.
;; NB: If proxy is unresolvable (i.e. the type hasn't been actually
;; defined at this point), %unproxy leaves the proxy type itself.  It'll
;; rejected by later phases.
(define (%unproxy-signature sig)
  (cond [(is-a? sig <proxy-type>) (%unproxy sig)]
        [(pair? sig)
         (let ([a (%unproxy-signature (car sig))]
               [d (%unproxy-signature (cdr sig))])
           (if (and (eq? a (car sig)) (eq? d (cdr sig)))
             sig                        ;avoid reallocating unchanged lists
             (cons a d)))]
        [else sig]))

(define (native-type signature :optional (ns #f))
  ;; If NS is given, tagged struct/union/enum are defined or referred in it.
  (define (tagged kind tag spec :optional (typespec #f))
    (cond [(and ns spec) (native-tag-define! ns kind tag spec typespec)]
          [ns (native-tag-ref ns kind tag)]
          [else (ecase kind
                  [(struct) (make-c-struct-type tag spec)]
                  [(union) (make-c-union-type tag spec)]
                  [(enum) (if spec
                            (make-c-enum-type tag typespec spec)
                            (make-c-enum-type tag (default-c-enum-base-type)
                                              '()))])]))
  (assume-type ns (<?> <native-tag-namespace>))
  (let rec ([signature (%unproxy-signature signature)]
            [signedness #f])
    (define (no-signedness)
      (when signedness
        (errorf "~a can't be used with ~s" signature signedness)))

    (match signature
      ;; Pass-through if already a native type instance
      [(? (cut is-a? <> <native-type>))
       (%attach-signedness signature signedness)]

      ;; Compound types

      ;; (.array element-type (dim ...))
      [('.array etype (dims ...))
       (no-signedness)
       (make-c-array-type (native-type etype ns) dims)]

      ;; (.struct tag (field-specs ...))
      [('.struct (? symbol? tag) (field-specs ...))
       (no-signedness)
       (tagged 'struct tag (%parse-field-specs field-specs ns))]
      ;; (.struct tag)  -- reference, or incomplete type
      [('.struct (? symbol? tag))
       (no-signedness)
       (tagged 'struct tag #f)]
      ;; (.struct (field-specs ...))  -- anonymous
      [('.struct (field-specs ...))
       (no-signedness)
       (make-c-struct-type #f (%parse-field-specs field-specs ns))]

      ;; (.union tag (field-specs ...))
      [('.union (? symbol? tag) (field-specs ...))
       (no-signedness)
       (tagged 'union tag (%parse-field-specs field-specs ns))]
      ;; (.union tag)  -- reference, or incomplete type
      [('.union (? symbol? tag))
       (no-signedness)
       (tagged 'union tag #f)]
      ;; (.union (field-specs ...))  -- anonymous
      [('.union (field-specs ...))
       (no-signedness)
       (make-c-union-type #f (%parse-field-specs field-specs ns))]

      ;; (.enum tag)  -- reference, or incomplete type
      [('.enum (? symbol? tag))
       (no-signedness)
       (tagged 'enum tag #f)]
      ;; (.enum [tag] [: signature] (enumerator ...))
      [('.enum . rest)
       (no-signedness)
       (receive (tag typespec enumerators) (%parse-enum-spec rest ns)
         (if tag
           (tagged 'enum tag enumerators typespec)
           (make-c-enum-type tag typespec enumerators)))]

      ;; (.function (arg-types ...) return-type)
      [('.function (arg-types ...) ret-type)
       (no-signedness)
       (make-c-function-type
        (native-type ret-type ns)
        (map (^[a] (if (eq? a '...) '... (native-type a ns)))
             arg-types))]

      ;; We ignore 'const' for now
      [('const type)
       (rec type signedness)]

      ;; Signedness
      [((and (or 'signed 'unsigned) s) type)
       (no-signedness)
       (rec type s)]

      [(or ('complex etype)
           (etype 'complex))
       (no-signedness)
       (let1 e (rec etype #f)
         (cond [(eqv? e <double>) <double-complex>]
               [(eqv? e <float>) <float-complex>]
               [(eqv? e <longdouble-complex>) <longdouble-complex>]
               [else (error "Invalid base type for complex:" etype)]))]

      ;; List with an inserted <native-type> instance, e.g. (,foo *),
      ;; (const ,foo *), (,foo **).  The remaining elements must be
      ;; modifier symbols (const, *, **, etc.).
      [(? (^l (and (list? l)
                   (any (cut is-a? <> <native-type>) l)
                   (every (^x (or (symbol? x) (is-a? x <native-type>))) l))))
       (let ([instances (filter (cut is-a? <> <native-type>) signature)]
             [modifiers (filter symbol? signature)])
         (unless (null? (cdr instances))
           (error "Native type signature can only contain one type instance:"
                  signature))
         (let1 normalized (symbol->string (%normalize-c-type-list modifiers))
           (unless (#/^\**$/ normalized)
             (error "Invalid native type signature:" signature))
           (%wrap-pointer-type (car instances) (string-length normalized))))]

      [((? list? main-t) suffix ...) (=> fail)
       (no-signedness)
       (let* ([suff (apply string-append (map x->string suffix))]
              [ptrs (regexp-replace-all* suff #/const/ "")]
              [m (#/^\**$/ ptrs)])
         (if m
           (let add-pointer ([t (rec main-t #f)]
                             [n (string-length (m 0))])
             (if (zero? n) t (add-pointer (make-c-pointer-type t) (- n 1))))
           (fail)))]

      ;; C-style list type form, e.g. (char*), (char *), (char const*),
      ;; (int **), (int* *).  Strip const and concatenate into a single
      ;; symbol, then re-parse.
      [((? symbol?) . (? (^r (every symbol? r))))
       (native-type (%normalize-c-type-list signature) ns)]

      ;; Simple symbol types
      [(? symbol?)
       (%attach-signedness
        (or
         ;; Primitive types
         (hash-table-get (%builtin-native-type-table) signature #f)
         (hash-table-get (%extended-native-type-table) signature #f)
         ;; Pointer type (trailing *)
         (and-let* ([decomp (%pointer-type-decompose signature)])
           (%wrap-pointer-type (native-type (car decomp) ns) (cdr decomp)))
         ;; c-string is a pseudo type name for <c-string> (NUL-terminated
         ;; C string).  It's not registered in the builtin table because
         ;; its C type name is "const char*".
         (and (eq? signature 'c-string) <c-string>)
         ;; Error
         (error "Unknown native type:" signature))
        signedness)]

      ;; Invalid signature.  We check typical errors for better
      ;; error message.
      [_
       (if-let1 c (cond [(is-a? signature <class>) signature]
                        [(and (list? signature)
                              (any (cut is-a? <> <class>) signature))]
                        [else #f])
         (cond
          [(eq? signature <char>)
           (error "You cannot use Scheme <char> class in native type \
                   signature.  Maybe you mean <c-char>?:" signature)]
          [(eq? signature <string>)
           (error "You cannot use Scheme <string> class in native type \
                   signature. Maybe you meant <c-string>?:" signature)]
          [else
           (error "You cannot include a class other than <native-type> in \
                   native type signature:" signature)])
         (error "Invalid native type signature:" signature))])))

;; Reverse table: native-type instance -> C type name symbol
(define %native-type->cname
  (let1 tab (make-hash-table 'eq?)
    (hash-table-for-each
     (%builtin-native-type-signature-table)
     (^[sig type]
       (hash-table-put! tab type sig)))
    (hash-table-for-each
     (%extended-native-type-table)
     (^[k v]
       (hash-table-put! tab v k)))
    (^[type] (hash-table-get tab type #f))))

;; Reverse field specs: list of (name type offset) -> typed-var-list
(define (%unparse-field-specs fields)
  (append-map
   (^[f]
     (let ([name (car f)]
           [sig (native-type->signature (cadr f))])
       (if (symbol? sig)
         (list (string->symbol
                (string-append (symbol->string name) "::"
                               (symbol->string sig))))
         (list (string->symbol
                (string-append (symbol->string name) "::"))
               sig))))
   fields))

;; Reverse enumerator alist ((id . value) ...) -> (enumerator ...), using the
;; bare-symbol form when the value matches the running auto-increment (0, then
;; previous+1), and (id value) otherwise.  Round-trips through native-type.
(define (%unparse-enumerators alist)
  (let loop ([as alist] [next 0] [acc '()])
    (if (null? as)
      (reverse acc)
      (let ([id (caar as)] [val (cdar as)])
        (loop (cdr as) (+ val 1)
              (cons (if (= val next) id (list id val)) acc))))))

;; (native-type->signature native-type) => S-expression signature
;;
;; Reverse of native-type: given a <native-type> instance, produce the
;; S-expression signature that native-type would accept.
;; Pointer types use shortest representation (e.g. char**).
(define (native-type->signature type)
  (assume-type type <native-type>)
  (cond
    ;; Primitive types (including void and c-string)
    [(%native-type->cname type)]
    ;; Pointer: collect depth, build name*...*
    [(is-a? type <c-pointer-type>)
     (let loop ([t type] [depth 0])
       (if (is-a? t <c-pointer-type>)
         (loop (~ t'pointee-type) (+ depth 1))
         (let1 base (native-type->signature t)
           (string->symbol
            (string-append (x->string base)
                           (make-string depth #\*))))))]
    ;; Array
    [(is-a? type <c-array-type>)
     `(.array ,(native-type->signature (~ type'element-type))
              ,(~ type'dimensions))]
    ;; Struct
    [(is-a? type <c-struct-type>)
     `(.struct ,@(cond-list [(~ type'tag)])
               ,@(cond-list [(~ type'fields) => %unparse-field-specs]))]
    ;; Union
    [(is-a? type <c-union-type>)
     `(.union ,@(cond-list [(~ type'tag)])
              ,@(cond-list [(~ type'fields) => %unparse-field-specs]))]
    ;; Enum
    [(is-a? type <c-enum-type>)
     `(.enum ,@(cond-list [(~ type'tag)])
             ,@(cond-list [(~ type'type-spec)
                           @ `(: ,(native-type->signature (~ type'type-spec)))])
             ,(%unparse-enumerators (~ type'enumerator-alist)))]
    ;; Function
    [(is-a? type <c-function-type>)
     (let ([args (map native-type->signature (~ type'argument-types))]
           [ret (native-type->signature (~ type'return-type))])
       `(.function ,(if (~ type'variadic?)
                      (append args '(...))
                      args)
                   ,ret))]
    ;; Opaque
    [(is-a? type <c-opaque-type>) (~ type'c-type-name)]
    [else (error "Cannot produce signature for native type:" type)]))

;;;
;;; Native Wrapper
;;;

;; Native wrappers allow to access native aggregate objects as if they're
;; Gauche's objects.  For example, a native handle of (.struct (a::int b::int))
;; can beecome an instance with slot 'a and 'b.
;;
;; C-struct and c-union behave like <object>, whose fields can be accessed
;; like slots.  C-array behaves like a sequence.
;;
;; Note that there's no definite mappings between native types and Gauche
;; object system.  For example. the size of unbounded array in C type
;; can't be automatically determined.  What we provide is mainly for
;; the convenience to cover typical patterns, but you may need to use
;; underlying handles occasionally.
;;
;; One caveat is the difference of an aggregate object itself and a pointer
;; to an aggregate object.  In the native type system, these two are
;; distinguished.  Wrapped handle doesn't distinguish them.  At Gauche level,
;; they're mostly interchangeable, except when mutation is involved.

(define-class <native-wrapper-meta> (<class>)
  ((native-type :init-keyword :native-type)
   ;; Global table to keep class vs type correspondence
   (type->class :allocation :class
                :init-form (atom (make-hash-table 'eq?)))))

(define-class <native-wrapper-mixin> ()
  ((%handle :init-keyword :%handle))
  :metaclass <native-wrapper-meta>)

(define-inline %wh
  (getter-with-setter
   (^[wrapper] (slot-ref wrapper '%handle))
   (^[wrapper handle] (slot-set! wrapper '%handle handle))))

(define-class <wrapped-c-pointer> (<native-wrapper-mixin>)
  ())

(define-class <wrapped-c-array> (<sequence> <native-wrapper-mixin>)
  ())

(define-class <wrapped-c-struct> (<native-wrapper-mixin>)
  ())

(define-class <wrapped-c-union> (<native-wrapper-mixin>)
  ())

;; Slot-override qualifies
;;
;;  slot-override : (override-spec ...)
;;  override-spec : (slot-name :field-name field-name
;;                             :ref-converter expr
;;                             :set!-converter expr
;;                             :ref expr
;;                             :set! expr)
;;
;;  All keyword parameters are optional.
;;   :field-name specifies the original field name of struct/union.
;;       Can be used to expose it with different slot name.
;;   :ref-converter / :set!-converter specifies conversion procedure
;;       from/to the stored value.
;;   :ref / :set! is to completely override the virtual slot's
;;       slot-ref and slot-set! handler.

(define (%make-native-wrapper-class type name slot-overrides)
  (define (make-class type)
    (typecase type
      [<c-struct-type>
       (make <native-wrapper-meta>
         :name name :supers (list <wrapped-c-struct>)
         :native-type type
         :slots (map build-slot (%struct/union-fields type)))]
      [<c-union-type>
       (make <native-wrapper-meta>
         :name name :supers (list <wrapped-c-union>)
         :native-type type
         :slots (map build-slot (%struct/union-fields type)))]
      [<c-array-type>
       (make <native-wrapper-meta>
         :name name :supers (list <wrapped-c-array>)
         :native-type type)]
      [else #f]))
  ;; overrides : ((field-name slot-name kv-list ...) ...)
  (define overrides
    (map (^[spec]
           (let* ([slot-name (car spec)]
                  [kv-list (cdr spec)]
                  [field-name (get-keyword :field-name kv-list slot-name)])
             `(,field-name ,slot-name ,@kv-list)))
         slot-overrides))
  (define (get-slot-name field-name)
    (if-let1 ovr (alist-ref overrides field-name)
      (car ovr)
      field-name))
  (define (get-ref-proc field-name)
    (or (and-let1 ovr (alist-ref overrides field-name)
          (or (and-let1 cv (get-keyword :ref-converter (cdr ovr) #f)
                (^o (%wrap (cv (native. (%wh o) field-name)))))
              (get-keyword :ref (cdr ovr) #f)))
        (^o (%wrap (native. (%wh o) field-name)))))
  (define (make-set-proc field-name cv)
    (^[o v] (set! (native. (%wh o) field-name) (cv v))))
  (define (get-set-proc field-name)
    (if-let1 ovr (alist-ref overrides field-name)
      (or (and-let1 cv (get-keyword :set!-converter (cdr ovr) #f)
            (make-set-proc field-name cv))
          (let1 p (get-keyword :set! (cdr ovr) (undefined))
            (cond [(eqv? p #f) #f]  ; expicit #f: make it read-only
                  [(undefined? p) (make-set-proc field-name values)]
                  [else p])))
      (make-set-proc field-name values)))
  ;; field : (field-name <type> <offset>)
  (define (build-slot field)
    (let* ([field-name (car field)]
           [slot-name (get-slot-name field-name)])
      `(,slot-name :init-keyword ,(make-keyword slot-name)
                   :allocation :virtual
                   :slot-ref ,(get-ref-proc field-name)
                   :slot-set! ,(get-set-proc field-name))))
  (or (cond
       [(c-pointer-type? type)
        (make-class (c-pointer-type-pointee type))]
       [(c-aggregate-type? type)
        (make-class type)]
       [else #f])
      (error "Cannot wrap a native handle with type" type)))

(define (%wrap value)
  (if (is-a? value <native-handle>)
    (wrap-native-handle value)
    value))

(define (%unwrap value)
  (if (is-a? value <native-wrapper-mixin>)
    (%wh value)
    value))


;; API
;;  Creates a class that wraps a native type TYPE.
(define (make-native-wrapper-class type
                                   :key (name #f)
                                        (slot-overrides '()))
  (assume-type type <native-type>)
  (assume-type slot-overrides <list>)
  (unless name
    (set! name (symbol-append '|wrapped | (~ type'name))))
  (or (atomic (class-slot-ref <native-wrapper-meta> 'type->class)
              (^t (hash-table-get t type #f)))
      (let1 c (%make-native-wrapper-class type name slot-overrides)
        (atomic (class-slot-ref <native-wrapper-meta> 'type->class)
                (^t (or (hash-table-get t type #f)
                        (begin (hash-table-put! t type c)
                               c)))))))

(define-method make ((class <native-wrapper-meta>) . initargs)
  (let* ([storage (make-u8vector (~ class'native-type'size))]
         [handle (make-native-handle (~ class'native-type) storage)]
         [instance (%wrap-native-handle class handle)])
    (initialize instance initargs)
    instance))

;; API
(define (wrap-native-handle handle)
  (assume-type handle <native-handle>)
  (cond [(null-pointer-handle? handle) #f]
        [(and-let* ([ (c-pointer-handle? handle) ]
                    [pt (c-pointer-type-pointee (native-handle-type handle))]
                    [ (c-aggregate-type? pt) ])
           (%wrap-native-handle (make-native-wrapper-class pt)
                                (native* handle)))]
        [else (%wrap-native-handle (make-native-wrapper-class
                                    (native-handle-type handle))
                                   handle)]))

(define (%wrap-native-handle class handle)
  (rlet1 instance (allocate-instance class '())
    (set! (%wh instance) handle)))

(define-method wrapped-handle ((obj <native-wrapper-mixin>)) (%wh obj))

(define-syntax define-native-wrapper-class
  (er-macro-transformer
   (^[f r c]
     (match f
       [(_ id native-type . opts)
        (let-keywords opts ([slot-overrides '()])
          (quasirename r
            `(define ,id (make-native-wrapper-class
                          ,native-type
                          :name ',id
                          :slot-overrides ,slot-overrides))))]))))

;; wrapped-c-array implements sequence protocol.
;; As a sequence, we only consider the first dimension.
;; However, ref generic function accepts multi-dimensional index
(define-method size-of ((wrapped <wrapped-c-array>))
  (let* ([h (%wh wrapped)]
         [dims (c-array-type-dimensions (native-handle-type h))])
    (if (integer? (car dims))
      (car dims)
      0)))

(define-method call-with-iterator ((coll <wrapped-c-array>) proc
                                   :allow-other-keys)
  (let ([i 0] [len (size-of coll)])
    (proc (^[] (>= i len)) (^[] (begin0 (ref coll i) (inc! i))))))

(define-method ref ((coll <wrapped-c-array>) (index <integer>))
  (%wrap (native-aref (%wh coll) index)))

(define-method (setter ref) ((coll <wrapped-c-array>) (index <integer>) val)
  (set! (native-aref (%wh coll) index) (%unwrap val)))

(define-method ref ((coll <wrapped-c-array>) (indices <list>))
  (%wrap (apply native-aref (%wh coll) indices)))

(define-method (setter ref) ((coll <wrapped-c-array>) (indices <list>) val)
  (apply (setter native-aref) (%wh coll)
         (append indices (list (%unwrap val)))))

(define-method referencer ((coll <wrapped-c-array>))
  (^[index] (ref coll index)))
(define-method modifier ((coll <wrapped-c-array>))
  (^[index val] (set! (ref coll index) val)))
