;;;
;;;  An example of FFI
;;;

;; This is to use libuuid API through gauche.ffi.  (Note: uuid feature
;; is available via rfc.uuid module.  This is purely for eexample).

(define-module ffi-libuuid
  (use gauche.native-type)
  (use gauche.ffi)
  (use gauche.uvector)
  (export uuid_t

          UUID_VARIANT_NCS
          UUID_VARIANT_DCE
          UUID_VARIANT_MICROSOFT
          UUID_VARIANT_OTHER
          UUID_VARIANT_SHIFT
          UUID_VARIANT_MASK
          UUID_TYPE_DCE_NIL
          UUID_TYPE_DCE_TIME
          UUID_TYPE_DCE_SECURITY
          UUID_TYPE_DCE_MD5
          UUID_TYPE_DCE_RANDOM
          UUID_TYPE_DCE_SHA1

          UUID_TYPE_SHIFT
          UUID_TYPE_MASK

          UUID_STR_LEN

          uuid-clear
          uuid-compare
          uuid-copy

          uuid-generate
          uuid-generate-random
          uuid-generate-time
          uuid-generate-time-safe
          uuid-generate-md5
          uuid-generate-sha1

          uuid-is-null

          uuid-parse
          uuid-parse-range

          uuid-unparse
          uuid-unparse-lower
          uuid-unparse-upper

          ;; uuid-time
          uuid-type
          uuid-variant
          uuid-get-template

          uvector->uuid_t/shared
          uuid_t->u8vector
          make-empty-uuid
          ))
(select-module ffi-libuuid)

;; typedef unsigned char uuid_t[16];
;; NB: If we use (.array char (16)), it maps to Scheme character array.
;; For uuid raw representation, it is really a uint8_t array.
(define-type uuid_t (native-type '(.array uint8_t (16))))

;; C API
;;   We specify :c-headers so that we can refer to #define-d constants
;;   by define-c-constant.  If you only need to use C functions and
;;   variables, you don't need headers.
(with-ffi (dlopen "libuuid") (:c-headers ("uuid/uuid.h"))
  ;; UUID Variant definitions
  (define-c-constant UUID_VARIANT_NCS)
  (define-c-constant UUID_VARIANT_DCE)
  (define-c-constant UUID_VARIANT_MICROSOFT)
  (define-c-constant UUID_VARIANT_OTHER)

  (define-c-constant UUID_VARIANT_SHIFT)
  (define-c-constant UUID_VARIANT_MASK)

  ;; UUID Type definitions
  (define-c-constant UUID_TYPE_DCE_NIL)
  (define-c-constant UUID_TYPE_DCE_TIME)
  (define-c-constant UUID_TYPE_DCE_SECURITY)
  (define-c-constant UUID_TYPE_DCE_MD5)
  (define-c-constant UUID_TYPE_DCE_RANDOM)
  (define-c-constant UUID_TYPE_DCE_SHA1)

  (define-c-constant UUID_TYPE_SHIFT)
  (define-c-constant UUID_TYPE_MASK)

  (define-c-constant UUID_STR_LEN)

  ;; Functions
  (define-c-function uuid-clear `(,uuid_t) 'void)
  (define-c-function uuid-compare `((const ,uuid_t) (const ,uuid_t)) 'int)
  (define-c-function uuid-copy `(,uuid_t (const ,uuid_t)) 'void)

  (define-c-function uuid-generate `(,uuid_t) 'void)
  (define-c-function uuid-generate-random `(,uuid_t) 'void)
  (define-c-function uuid-generate-time `(,uuid_t) 'void)
  (define-c-function uuid-generate-time-safe `(,uuid_t) 'int)
  (define-c-function uuid-generate-md5 `(,uuid_t (const ,uuid_t) (const char*) size_t) 'void)
  (define-c-function uuid-generate-sha1 `(,uuid_t (const ,uuid_t) (const char*) size_t) 'void)

  (define-c-function uuid-is-null `((const ,uuid_t)) 'int)

  (define-c-function uuid-parse `(c-string ,uuid_t) 'int)
  (define-c-function uuid-parse-range `((const char*) (const char*) ,uuid_t) 'int)
  (define-c-function %uuid-unparse `((const ,uuid_t) char*) 'void)
  (define-c-function %uuid-unparse-lower `((const ,uuid_t) char*) 'void)
  (define-c-function %uuid-unparse-upper `((const ,uuid_t) char*) 'void)

  ; uuid-time
  (define-c-function uuid-type `((const ,uuid_t)) 'int)
  (define-c-function uuid-variant `((const ,uuid_t)) 'int)

  (define-c-function uuid-get-template `(c-string) uuid_t)
  )

(define (%uuid-unparse-wrapper proc)
  (let1 buf (make-native-handle (native-type `(.array char (,UUID_STR_LEN))))
    (^[uuid]
      (proc uuid buf)
      (c-char*->string buf))))

(define uuid-unparse (%uuid-unparse-wrapper %uuid-unparse))
(define uuid-unparse-lower (%uuid-unparse-wrapper %uuid-unparse-lower))
(define uuid-unparse-upper (%uuid-unparse-wrapper %uuid-unparse-upper))

;; Some support routines

(define (uvector->uuid_t/shared uv)
  (assume (and (u8vector? uv) (= (u8vector-length uv) 16))
    "Argument must be a u8vector of length 16, but got:" uv)
  (make-native-handle uuid_t uv))

(define (make-empty-uuid)
  (uvector->uuid_t/shared (make-u8vector 16 0)))

(define (uuid_t->u8vector uuid)
  (assume-type uuid uuid_t)
  (rlet1 uv (make-u8vector 16)
    (dotimes [i 16]
      (u8vector-set! uv i (native-aref uuid i)))))
