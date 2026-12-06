;;;
;;; gauche.ffi.stubgen - C stub generation for the FFI subsystems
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

;; Generates the C code that implements FFI entities, as a <cgen-unit>.

(define-module gauche.ffi.stubgen
  (extend gauche.ffi)
  (use gauche.cgen)
  (use gauche.cgen.type)
  (use gauche.cgen.dyncomp)
  (use gauche.native-type)
  (use gauche.sequence)
  (use util.match)
  (export generate-ffi-c-code-unit))
(select-module gauche.ffi.stubgen)

;; Maximum number of variadic arguments supported by the switch-case kludge.
;; There is no portable way to convert a list of arguments to va_list, so
;; we generate an explicit switch-case that dispatches on the number of
;; extra args and calls the variadic function with that many literal args.
(define-constant *max-variadic-args* 12)

;; Utility.  (We have this in gauche.cgen.stub as well; maybe we can
;; export it, but needs better name if we do so.)
(define (join/comma strs) (string-join strs ", "))

;; Prefix prepended to every C identifier we emit for a with-ffi form.
;; The :stub subsystem compiles each form into its own DSO, where the plain
;; names can't collide, so it leaves this empty.  The :aot subsystem renders
;; every form of a source file into one C file, so it passes a per-unit
;; prefix to keep them apart.
(define ffi-c-name-prefix (make-parameter ""))

(define (ffi-cname fmt . args)
  (string-append (ffi-c-name-prefix) (apply format fmt args)))

;; Emits (to the decl part of the current unit) a C helper that converts
;; a non-flonum variadic argument to intptr_t.  The C type is inferred
;; from the Scheme value: an exact integer is passed as intptr_t (or
;; uintptr_t if it's beyond intptr_t), a string as const char*, a native
;; handle as its pointer, and a character as its codepoint.  On all the
;; ABIs we support, a pointer is passed as a variadic argument in the same
;; way as intptr_t, so we don't need separate call variants for them.
;; TODO: Passing 64bit integer on ILP32 platform needs more than this
;; (currently integers not fitting 32bit are rejected on ILP32).
;; It requires caller-side annoation, as the value itself can't determine
;; which strategy should be used.
(define (emit-vararg-unboxer-decl)
  (cgen-decl
   ;; This may be emitted more than once in the generated c code, hence guard.
   "#ifndef SCM_STUBGEN_VARARG_UNBOXER"
   "#define SCM_STUBGEN_VARARG_UNBOXER"
   "static intptr_t Scm__FFIVarargToIntptr(ScmObj obj, const char *name, int i)"
   "{"
   "    if (SCM_INTEGERP(obj)) {"
   "        if (SCM_BIGNUMP(obj) && Scm_Sign(obj) > 0)"
   "            return (intptr_t)Scm_IntegerToUintptr(obj);"
   "        return Scm_IntegerToIntptr(obj);"
   "    }"
   "    if (SCM_STRINGP(obj))"
   "        return (intptr_t)Scm_GetStringConst(SCM_STRING(obj));"
   "    if (SCM_NATIVE_HANDLE_P(obj))"
   "        return (intptr_t)Scm_NativeHandlePtr(SCM_NATIVE_HANDLE(obj));"
   "    if (SCM_CHARP(obj))"
   "        return (intptr_t)SCM_CHAR_VALUE(obj);"
   "    Scm_Error(\"FFI: %s: variadic argument %d must be a number, \""
   "              \"a string, a character or a native pointer, but got: %S\","
   "              name, i, obj);"
   "    return 0;                   /* dummy */"
   "}"
   "#endif /*SCM_STUBGEN_VARARG_UNBOXER*/"))

;;;
;;; On-the-fly sub-stub generation for float variadic arguments
;;;

;; When a variadic FFI function is called with one or more floating-point
;; extra arguments, the simple intptr_t switch-case cannot represent them
;; correctly.
;;
;; We handle this by generating, compiling, and loading a tiny "sub-stub"
;; DSO on the first call with each new (nvargs, float-mask) combination.
;; Subsequent calls with the same pattern look up the cached SUBR in a
;; per-function hash table and dispatch directly.
;;
;; Key encoding: key = (nvargs << *max-variadic-args*) | float-mask
;;   float-mask is a bitmask, bit i set means variadic arg i is a double

;; Called from the generated outer SUBR's float dispatch path (via
;; Scm_ApplyRec).  Generates a sub-stub for the specific type pattern
;; encoded in KEY, loads it, and returns the SUBR.
;;
;; fixed-arg-types : list of <native-type> for the fixed parameters
;; ret-type        : <native-type> for the return value
;; fn-ptr-scm      : intptr_t-as-Scheme-integer encoding the C function ptr
;; key             : integer (nvargs << *max-variadic-args*) | float-mask
;; c-name          : string, C-safe name of the outer function, carrying
;;                   the unit's C-name prefix (see ffi-substub-name), so
;;                   that the symbol registered below is unique
(define (%generate-float-substub fixed-arg-types ret-type fn-ptr-scm key c-name)
  (let* ([nvargs     (ash key (- *max-variadic-args*))]
         [float-mask (logand key (- (ash 1 *max-variadic-args*) 1))]
         [unit       (build-substub-unit fixed-arg-types ret-type
                                         nvargs float-mask key c-name)]
         [setup-sym  (string->symbol (format "substub-setup-~a-~x" c-name key))])
    (cgen-dynamic-load unit)
    (let1 setup (module-binding-ref (find-module 'gauche.ffi.stubgen) setup-sym)
      (if (c-pointer-like-type? ret-type)
        (setup fn-ptr-scm ret-type)
        (setup fn-ptr-scm)))))

;; Build a <cgen-unit> such that, when compiled and loaded, registers in
;; gauche.ffi.stubgen a setup procedure named substub-setup-CNAME-KEY.
;; That procedure takes the C function pointer (as Scheme integer) and
;; optionally the return type (for pointer-returning functions), and
;; returns the configured sub-stub SUBR.
;;
;; The sub-stub takes a flat ScmObj array:
;;   args[0..nfixed-1]             : fixed arguments (unboxed by fixed-arg-types)
;;   args[nfixed..nfixed+nvargs-1] : variadic arguments
;;                                   (double if float-mask bit set, else intptr_t)
;; data: the C function pointer (stored by the setup function)
(define (build-substub-unit fixed-arg-types ret-type nvargs
                            float-mask key c-name)
  (let* ([nfixed     (length fixed-arg-types)]
         [ptr-ret?   (c-pointer-like-type? ret-type)]
         [ret-typevar (and ptr-ret? "ss_rettype_")]
         ;; C type of the variadic function pointer, used for the cast in the call
         [ret-c      (%type->c-type ret-type)]
         [fixed-c-str (if (null? fixed-arg-types)
                        "void"
                        (join/comma (map %type->c-type fixed-arg-types)))]
         [fn-cast    (format "(~a (*)(~a, ...))" ret-c fixed-c-str)]
         [unit-name  (format "ffi_substub_~x" key)]
         ;; Names for the setup function registered in gauche.ffi.stubgen
         [setup-c-name   (format "substub_setup_~a_~x_" c-name key)]
         [setup-scm-name (format "substub-setup-~a-~x" c-name key)]
         ;; setup takes fn-ptr-scm; pointer-return variant also takes ret-type
         [setup-nargs    (if ptr-ret? 2 1)])
    (define unit
      (make <cgen-unit>
        :name unit-name
        :preamble (list "/* Generated FFI float variadic sub-stub.  Do not edit. */")
        :init-name unit-name))
    (parameterize ([cgen-current-unit unit])
      (cgen-decl "#include <gauche.h>")
      (emit-vararg-unboxer-decl)
      ;; Static rettype variable for pointer return boxing (populated in init)
      (when ptr-ret?
        (cgen-decl "static ScmObj ss_rettype_ = SCM_FALSE;"))
      ;; The sub-stub function
      (cgen-body "static ScmObj ss_fn_(ScmObj *args SCM_UNUSED, int nargs SCM_UNUSED, void *data)")
      (cgen-body "{")
      ;; Unbox fixed arguments
      (for-each-with-index
       (lambda (i type)
         (cgen-body (format "    ~a arg~a = ~a;"
                            (%type->c-type type)
                            i
                            (%type->unbox-expr type (format "args[~a]" i)))))
       fixed-arg-types)
      ;; Unbox variadic arguments: double if float-mask bit set, else intptr_t
      (let loop ([i 0])
        (when (< i nvargs)
          (let* ([is-float (logbit? i float-mask)]
                 [c-type   (if is-float "double" "intptr_t")]
                 [unbox    (if is-float
                             (format "Scm_GetDouble(args[~a])" (+ nfixed i))
                             ;; The outer SUBR has already checked the
                             ;; argument, so the name is just for safety.
                             (format "Scm__FFIVarargToIntptr(args[~a], ~a, ~a)"
                                     (+ nfixed i) (cgen-safe-string c-name)
                                     (+ nfixed i 1)))])
            (cgen-body (format "    ~a va~a = ~a;" c-type i unbox)))
          (loop (+ i 1))))
      ;; Build the call: cast data to the variadic fn ptr type and call it
      (let* ([all-args (join/comma
                        (append (map (^i (format "arg~a" i)) (iota nfixed))
                                (map (^i (format "va~a"  i)) (iota nvargs))))]
             [call-expr (format "(~a data)(~a)" fn-cast all-args)])
        (cgen-body (format "    return ~a;"
                           (%type->box-expr ret-type call-expr ret-typevar))))
      (cgen-body "}")
      ;; Setup function: called by %generate-float-substub after dynamic loading.
      ;; args[0] = fn-ptr-scm (intptr_t encoded as Scheme integer)
      ;; args[1] = ret-type Scheme object (only for pointer-returning functions)
      ;; Sets ss_rettype_ (if needed) and returns the configured sub-stub SUBR.
      (cgen-body (format "static ScmObj ~a(ScmObj *args SCM_UNUSED, int nargs SCM_UNUSED, void *data SCM_UNUSED)"
                         setup-c-name))
      (cgen-body "{")
      (cgen-body "    void *fn_ = (void*)(intptr_t)Scm_IntegerToIntptr(args[0]);")
      (when ptr-ret?
        (cgen-body "    ss_rettype_ = args[1];"))
      (cgen-body (format "    return Scm_MakeSubr(ss_fn_, fn_, ~a, 0, SCM_FALSE);" (+ nfixed nvargs)))
      (cgen-body "}")
      ;; Init: register the setup function in gauche.ffi.stubgen so Scheme can
      ;; retrieve and call it after cgen-dynamic-load returns.
      (cgen-init
       "    {"
       "    ScmModule *m_ = SCM_FIND_MODULE(\"gauche.ffi.stubgen\", 0);"
       (format "    Scm_Define(m_, SCM_SYMBOL(SCM_INTERN(~a))," (cgen-safe-string setup-scm-name))
       (format "               Scm_MakeSubr(~a, NULL, ~a, 0, SCM_FALSE));" setup-c-name setup-nargs)
       "    }"))
    unit))

;;;
;;; Type helpers operating on <native-type> instances
;;;

;; All type information has already been resolved to <native-type> by
;; parse-define-c-function in gauche.ffi.  These helpers extract the
;; C code fragments needed to emit the stub.

;; True if a native type is compound (pointer, array, struct, union,
;; or function pointer).  Compound types are passed as native handles.
(define (compound-native-type? type)
  (or (is-a? type <c-pointer-type>)
      (is-a? type <c-array-type>)
      (is-a? type <c-struct-type>)
      (is-a? type <c-union-type>)
      (is-a? type <c-function-type>)))

;; Name of the static ScmObj variable that holds the return type for boxing
;; for a function that returns a <c-pointer-type>.
(define (ffi-rettype-varname cfn)
  (ffi-cname "ffi_rettype_~a" (~ cfn'c-name)))

;; Name of the static ScmObj variable that holds the fixed arg types list
;; for a variadic function (used by %generate-float-substub at call time).
(define (ffi-substub-argtypes-varname cfn)
  (ffi-cname "ffi_substub_argtypes_~a" (~ cfn'c-name)))

;; Name of the static ScmObj variable that holds the return type Scheme object
;; for a variadic function (passed to %generate-float-substub).
(define (ffi-substub-rettype-varname cfn)
  (ffi-cname "ffi_substub_rettype_~a" (~ cfn'c-name)))

;; Name of the static ScmObj hash table used to cache per-pattern sub-stubs
;; for a variadic function.
(define (ffi-substub-table-varname cfn)
  (ffi-cname "ffi_substub_table_~a" (~ cfn'c-name)))

;; Name of the static ScmInternalMutex variable to lock substub table.
(define (ffi-substub-mutex-varname cfn)
  (ffi-cname "ffi_substub_mutex_~a" (~ cfn'c-name)))

;;
;; Callback static-variable name helpers.
;;
;; Each <foreign-c-callback> emits its own C function plus a small set of
;; per-callback static variables, populated in ffisetup before any call.
;;

;; Cache for the resolved Scheme procedure (lazy via SCM_BIND_PROC).
(define (ccb-proc-varname ccb)
  (ffi-cname "cb_~a_proc" (~ ccb'c-name)))

;; Module to look the Scheme procedure up in (the with-ffi caller's module).
(define (ccb-mod-varname ccb)
  (ffi-cname "cb_~a_mod" (~ ccb'c-name)))

;; Pointee <native-type> for the i-th argument, only used when arg-types[i]
;; is a <c-pointer-type>.  Lets us wrap incoming raw C pointers in native handles
;; when boxing.
(define (ccb-argtype-varname ccb i)
  (ffi-cname "cb_~a_argtype_~a" (~ ccb'c-name) i))

;; Pointee <native-type> for the return, only used when return-type is a
;; <c-pointer-type>.  Required to box a Scheme-returned handle back into a C
;; pointer with the right type tag.  (Currently the unbox path uses
;; Scm_NativeHandlePtr directly and does not need this, but we still
;; declare it for symmetry with the function side.)
(define (ccb-rettype-varname ccb)
  (ffi-cname "cb_~a_rettype" (~ ccb'c-name)))

;; Name of the C function implementing a callback.  Its address is handed to
;; the foreign code, and it is static, so prefixing it is safe.
(define (ccb-c-fname ccb)
  (ffi-cname "~a" (~ ccb'c-name)))

;; These take the c-name string, since that is what the emitters have at hand.
;; Static function pointer holding the address of the foreign function.
(define (ffi-fn-varname c-name) (ffi-cname "ffi_fn_~a" c-name))
;; SUBR body function wrapping the foreign function.
(define (ffi-subr-varname c-name) (ffi-cname "ffi_subr_~a" c-name))
;; The unit's setup function.
(define (ffi-setup-fname) (ffi-cname "ffisetup"))

;; Variable static-variable name helpers.  Each <foreign-c-variable> has
;; a static pointer to the C variable, populated in ffisetup, and a pair
;; of SUBRs to read and write it.
(define (cvar-ptr-varname cvar)    (ffi-cname "ffi_var_~a" (~ cvar'c-name)))
(define (cvar-getter-fname cvar)   (ffi-cname "ffi_getter_~a" (~ cvar'c-name)))
(define (cvar-setter-fname cvar)   (ffi-cname "ffi_setter_~a" (~ cvar'c-name)))
;; Only for pointer-typed and aggregate-typed variables: the type to box
;; the value with, or to make the handle with.
(define (cvar-type-varname cvar)   (ffi-cname "ffi_vartype_~a" (~ cvar'c-name)))
;; Only for aggregate-typed variables: the native handle referring to the
;; variable's storage, made in ffisetup.  The getter returns it.
(define (cvar-handle-varname cvar) (ffi-cname "ffi_varhandle_~a" (~ cvar'c-name)))

;; The name the runtime float sub-stub machinery keys off.  The generated
;; code passes it to %generate-float-substub, which derives from it both a C
;; identifier and a Scheme symbol registered in gauche.ffi.stubgen.  That
;; symbol is shared process-wide, so it has to carry the prefix too---
;; otherwise two same-named variadic functions rendered into one C file by
;; the :aot subsystem would fight over it.
(define (ffi-substub-name c-name) (ffi-cname "~a" c-name))

;; Convert a <native-type> to a C type string.
(define (%type->c-type type)
  (etypecase type
    [<c-pointer-type>
     (string-append (%type->c-type (~ type'pointee-type)) "*")]
    [<c-array-type>
     (string-append (%type->c-type (~ type'element-type)) "*")]
    [<c-struct-type>
     (if (~ type'tag) (format "struct ~a" (~ type'tag)) "struct /*anon*/")]
    [<c-union-type>
     (if (~ type'tag) (format "union ~a" (~ type'tag)) "union /*anon*/")]
    [<c-function-type>
     "void*"]                           ; function pointers used as opaque void*
    ;; An enum is passed as its base type.  Its own c-type-name may name a
    ;; tag the generated stub can't see, and with an explicit base type it
    ;; is C23 syntax ("enum foo : uint8_t"), so we never emit it.
    [<c-enum-type> (%type->c-type (c-enum-type-base-type type))]
    [<native-type> (~ type'c-type-name)]))

;; Emit a check that the Scheme value ARG-EXPR (a C expression yielding
;; ScmObj) can be unboxed to TYPE, before unboxing it.
;; NAME-LIT is the C string literal of the Scheme function name.
(define (emit-arg-check type arg-expr name-lit i)
  (cgen-body
   (format "    if (!~a(~a))" (~ type'c-typecheck-name) arg-expr)
   (format "        Scm_Error(\"FFI: %s: argument %d must be of type %s, \
                                but got: %S\", ~a, ~a, ~a, ~a);"
           name-lit (+ i 1) (cgen-safe-string (x->string (~ type'name)))
           arg-expr)))

;; Generate a C expression that unboxes a Scheme value to a C value.
;; arg-expr: C string expression yielding ScmObj.
;; For <c-pointer-type> types, extracts the raw pointer from the native handle.
(define (%type->unbox-expr type arg-expr)
  (cond
   [(c-pointer-like-type? type)
    ;; Extract void* from the native handle and cast to the C pointer type.
    ;; Scm_NativeHandlePtr is the public accessor for the pointer field.
    (format "(~a)Scm_NativeHandlePtr(SCM_NATIVE_HANDLE(~a))"
            (%type->c-type type) arg-expr)]
   [else
    (let1 unboxer (~ type'c-unboxer-name)
      (if (or (not unboxer) (equal? unboxer ""))
        (errorf "No unboxer for type: ~s" type)
        (format "~a(~a)" unboxer arg-expr)))]))

;; Generate a C expression that boxes a C value back to a Scheme object.
;; val-expr: C string expression yielding the C value.
;; For <c-pointer-type> return types, type-var is the name of a static ScmObj
;; variable that holds the native type object (populated during ffisetup).
(define (%type->box-expr type val-expr :optional (type-var #f))
  (cond
   [(c-pointer-like-type? type)
    (unless type-var
      (errorf "type-var required for boxing <c-pointer-type> return type: ~s" type))
    ;; Wrap the raw C pointer in a native handle using the stored type object.
    (format "Scm_MakeNativeHandleSimple((void*)(~a), ~a)" val-expr type-var)]
   [else
    (let1 boxer (~ type'c-boxer-name)
      (if (or (not boxer) (equal? boxer ""))
        (errorf "No boxer for type: ~s" type)
        (format "~a(~a)" boxer val-expr)))]))

;;;
;;; C code emitters
;;; Each emitter takes a <foreign-c-function> instance.
;;;

;; Emit function pointer variable (decl section).
;; e.g.: static int (*ffi_fn_mylib_add)(int, int) = NULL;
;; Variadic: static int (*ffi_fn_printf)(const char*, ...) = NULL;
(define (emit-fn-ptr-decl cfn)
  (let* ([c-name    (~ cfn'c-name)]
         [arg-types (~ cfn'arg-types)]
         [ret-type  (~ cfn'return-type)]
         [variadic? (~ cfn'variadic?)]
         [ret-c     (%type->c-type ret-type)]
         [arg-c-str (if (null? arg-types)
                      "void"
                      (join/comma (map %type->c-type arg-types)))])
    (cgen-decl (format "static ~a (*~a)(~a~a) = NULL;"
                       ret-c (ffi-fn-varname c-name) arg-c-str
                       (if variadic? ", ..." "")))))

;; Emit the SUBR function for one FFI function (body section).
;; Dispatches to the variadic variant when cfn has variadic? set.
(define (emit-subr-body cfn)
  (if (~ cfn'variadic?)
    (emit-variadic-subr-body cfn)
    (emit-fixed-subr-body cfn)))

;; Emit the SUBR for a fixed-arity (non-variadic) FFI function.
(define (emit-fixed-subr-body cfn)
  (let* ([scm-name  (~ cfn'scheme-name)]
         [c-name    (~ cfn'c-name)]
         [arg-types (~ cfn'arg-types)]
         [ret-type  (~ cfn'return-type)]
         ;; For <c-pointer-type> return types we use a per-function static ScmObj
         ;; variable (populated during ffisetup) to hold the type for boxing.
         [ret-typevar (and (c-pointer-like-type? ret-type)
                           (ffi-rettype-varname cfn))]
         ;; NB: be careful that cgen-safe-string output may still contain '%'.
         [name-lit  (cgen-safe-string (symbol->string scm-name))])
    (cgen-body
     (format "static ScmObj ~a(ScmObj *args SCM_UNUSED, int nargs SCM_UNUSED, void *data SCM_UNUSED)"
             (ffi-subr-varname c-name)))
    (cgen-body "{")
    ;; Guard: function pointer must have been set up
    (cgen-body (format "    if (~a == NULL)" (ffi-fn-varname c-name)))
    (cgen-body (format "        Scm_Error(\"FFI: %s is not initialized; call with-ffi first\", ~a);"
                       name-lit))
    ;; Check and unbox each argument into a typed C local variable
    (for-each-with-index
     (lambda (i arg-type)
       (let* ([arg    (format "args[~a]" i)]
              [c-type (%type->c-type arg-type)]
              [unbox  (%type->unbox-expr arg-type arg)])
         (emit-arg-check arg-type arg name-lit i)
         (cgen-body (format "    ~a arg~a = ~a;" c-type i unbox))))
     arg-types)
    ;; Build the call expression and box the result
    (let1 call-expr
        (format "~a(~a)"
                (ffi-fn-varname c-name)
                (join/comma (map (^i (format "arg~a" i))
                                 (iota (length arg-types)))))
      (cgen-body (format "    return ~a;"
                         (%type->box-expr ret-type call-expr ret-typevar))))
    (cgen-body "}")))

;; Emit the SUBR for a variadic FFI function.
;;
;; The SUBR is registered with required=nfixed, optional=1 so the VM
;; collects any extra arguments into a rest list passed as args[nfixed].
;;
;; On each call we scan that rest list to build a float_mask (bit i set when
;; variadic arg i is a flonum).  Two dispatch paths follow:
;;
;;   float_mask == 0 (all-integer path):
;;     Unbox every extra arg as intptr_t and use the pre-generated
;;     switch-case, which covers 0..SCM_STUBGEN_MAX_VARIADIC_ARGS args.
;;
;;   float_mask != 0 (float path):
;;     Encode the pattern as key = (nvargs << MAX) | float_mask.
;;     Look it up in a per-function hash table.
;;     On a miss, call %generate-float-substub which compiles a small DSO
;;     tailored to that exact (int/double) type pattern and returns a SUBR.
;;     The SUBR is cached in the table for all future calls.
;;     Then flatten args[0..nfixed-1] + the rest list into a temporary array
;;     and call the sub-stub's C function directly (no Scheme overhead).
(define (emit-variadic-subr-body cfn)
  (let* ([scm-name    (~ cfn'scheme-name)]
         [c-name      (~ cfn'c-name)]
         [arg-types   (~ cfn'arg-types)]
         [ret-type    (~ cfn'return-type)]
         [nfixed      (length arg-types)]
         [ret-typevar (and (c-pointer-like-type? ret-type)
                           (ffi-rettype-varname cfn))]
         [va-unbox    (format "Scm__FFIVarargToIntptr(SCM_CAR(lst_), ~a, ~a + i_ + 1)"
                              (cgen-safe-string (symbol->string scm-name))
                              nfixed)]
         [table-var   (ffi-substub-table-varname cfn)]
         [mutex-var   (ffi-substub-mutex-varname cfn)]
         [argtypes-var(ffi-substub-argtypes-varname cfn)]
         [rettype-var (ffi-substub-rettype-varname cfn)]
         [name-lit    (cgen-safe-string (symbol->string scm-name))])
    (cgen-body
     (format "static ScmObj ~a(ScmObj *args SCM_UNUSED, int nargs SCM_UNUSED, void *data SCM_UNUSED)"
             (ffi-subr-varname c-name)))
    (cgen-body "{")
    ;; Guard: function pointer must have been set up
    (cgen-body #"    if (~(ffi-fn-varname c-name) == NULL)"
               #"        Scm_Error(\"FFI: %s is not initialized; \
                                     call with-ffi first\", ~name-lit);")
    ;; Check and unbox fixed arguments.  The float path below passes args
    ;; to the sub-stub, which unboxes them again; they're checked here.
    ;; The variadic arguments are unboxed by Scm_GetDouble or
    ;; Scm__FFIVarargToIntptr, both of which check the type.
    (for-each-with-index
     (^[i arg-type]
       (let* ([arg    (format "args[~a]" i)]
              [c-type (%type->c-type arg-type)]
              [unbox  (%type->unbox-expr arg-type arg)])
         (emit-arg-check arg-type arg name-lit i)
         (cgen-body (format "    ~a arg~a = ~a;" c-type i unbox))))
     arg-types)
    ;; args[nfixed] is the rest list of variadic Scheme arguments
    (cgen-body
     #"    ScmObj vargs_ = args[~nfixed];"
     #"    int nvargs_ = Scm_Length(vargs_);"
     #"    if (nvargs_ > SCM_STUBGEN_MAX_VARIADIC_ARGS)"
     #"        Scm_Error(\"FFI: %s: too many \
                           variadic arguments (max %d, got %d)\","
     #"                  ~name-lit, SCM_STUBGEN_MAX_VARIADIC_ARGS, nvargs_);"
     ;; Compute float mask by scanning the rest list.  We also check
     ;; non-flonum arguments here, so that the error message has the
     ;; Scheme name even if we take the float path.
     #"    int float_mask_ = 0;"
     #"    {"
     #"        ScmObj lst_ = vargs_;"
     #"        for (int i_ = 0; i_ < nvargs_; i_++) {"
     #"            if (SCM_FLONUMP(SCM_CAR(lst_))) float_mask_ |= (1 << i_);"
     #"            else (void)~|va-unbox|;"
     #"            lst_ = SCM_CDR(lst_);"
     #"        }"
     "    }")
    ;; ---- All-integer path ----
    (cgen-body
     #"    if (float_mask_ == 0) {"
     #"        intptr_t va_[SCM_STUBGEN_MAX_VARIADIC_ARGS];"
     #"        {"
     #"            ScmObj lst_ = vargs_;"
     #"            for (int i_ = 0; i_ < nvargs_; i_++) {"
     #"                va_[i_] = ~|va-unbox|;"
     #"                lst_ = SCM_CDR(lst_);"
     #"            }"
     #"        }"
     #"        switch (nvargs_) {")
    (dotimes [n (+ *max-variadic-args* 1)]
      (let* ([fixed-args (map (^i (format "arg~a" i)) (iota nfixed))]
             [var-args   (map (^i (format "va_[~a]" i)) (iota n))]
             [all-args   (join/comma (append fixed-args var-args))]
             [call-expr  (format "~a(~a)" (ffi-fn-varname c-name) all-args)])
        (cgen-body (format "        case ~a: return ~a; break;"
                           n (%type->box-expr ret-type call-expr
                                              ret-typevar)))))
    (cgen-body
     #"        default: Scm_Error(\"BUG: nvargs_ check above failed\"); return SCM_UNDEFINED;"
     #"        }")
    ;; ---- Float path ----
    (cgen-body
     #"    } else {"
     ;; Encode type pattern as integer key
     #"        int key_ = (nvargs_ << ~|*max-variadic-args*|) | float_mask_;"
     ;; Flatten fixed args + rest list into flat_ array.
     ;; We need to copy everything from args[], as calling
     ;; Scm_ApplyRec can change VM stack.
     #"        int total_ = ~|nfixed| + nvargs_;"
     #"        ScmObj flat_[~|nfixed| + SCM_STUBGEN_MAX_VARIADIC_ARGS];"
     #"        for (int i_ = 0; i_ < ~|nfixed|; i_++) flat_[i_] = args[i_];"
     #"        {"
     #"            ScmObj lst_ = vargs_;"
     #"            for (int i_ = 0; i_ < nvargs_; i_++) { flat_[~|nfixed| + i_] = SCM_CAR(lst_); lst_ = SCM_CDR(lst_); }"
     #"        }"
     ;; Lazy-initialize the per-function sub-stub table
     #"        SCM_INTERNAL_MUTEX_LOCK(~mutex-var);"
     #"        if (SCM_FALSEP(~table-var))"
     #"            ~table-var = Scm_MakeHashTableSimple(SCM_HASH_EQ, 4);"
     ;; Look up the sub-stub for this pattern
     #"        ScmObj sub_ = Scm_HashTableRef(SCM_HASH_TABLE(~table-var), SCM_MAKE_INT(key_), SCM_FALSE);"
     #"        SCM_INTERNAL_MUTEX_UNLOCK(~mutex-var);"
     #"        if (SCM_FALSEP(sub_)) {"
     ;; Call %generate-float-substub to compile the sub-stub on the fly
     ;; (We call it outside the lock.  Running it simultaneously wastes
     ;;  cycle but safe.)
     #"            static ScmObj generate_float_substub_proc = SCM_UNDEFINED;"
     #"            ScmModule *m_ = SCM_FIND_MODULE(\"gauche.ffi.stubgen\", 0);"
     #"            SCM_BIND_PROC(generate_float_substub_proc,"
     #"                          \"%generate-float-substub\","
     #"                          SCM_FIND_MODULE(\"gauche.ffi.stubgen\", 0));"
     #"            ScmObj fnptr_ = Scm_IntptrToInteger((intptr_t)(void*)~(ffi-fn-varname c-name));"
     #"            sub_ = Scm_ApplyRec(generate_float_substub_proc,"
     #"                                Scm_List(~argtypes-var,"
     #"                                         ~rettype-var,"
     #"                                         fnptr_,"
     #"                                         SCM_MAKE_INT(key_),"
     #"                                         SCM_MAKE_STR(\"~(ffi-substub-name c-name)\"), NULL));"
     #"            SCM_INTERNAL_MUTEX_LOCK(~mutex-var);"
     #"            Scm_HashTableSet(SCM_HASH_TABLE(~table-var), SCM_MAKE_INT(key_), sub_, 0);"
     #"            SCM_INTERNAL_MUTEX_UNLOCK(~mutex-var);"
     #"        }"
     #"        return SCM_SUBR_FUNC(sub_)(flat_, total_, SCM_SUBR_DATA(sub_));"
     #"    }")
    (cgen-body "}")))

;;
;; Callback emitters
;;

;; Emit the static-variable declarations for one <foreign-c-callback>:
;;   - cached Scheme procedure (lazy via SCM_BIND_PROC)
;;   - target module (filled in ffisetup; SCM_BIND_PROC needs it)
;;   - per-pointer-arg type object (used to box raw C pointers as
;;     <native-handle> when invoking the Scheme procedure)
;;   - return-type object (declared for symmetry; not currently used by the
;;     unbox path but reserved for future use, e.g. converting a Scheme
;;     return value to a typed handle).
(define (emit-callback-decls ccb)
  (cgen-decl (format "static ScmObj ~a = SCM_UNDEFINED;"
                     (ccb-proc-varname ccb))
             (format "static ScmModule *~a = NULL;"
                     (ccb-mod-varname ccb)))
  (for-each-with-index
   (^[i atype]
     (when (c-pointer-like-type? atype)
       (cgen-decl (format "static ScmObj ~a = SCM_FALSE;"
                          (ccb-argtype-varname ccb i)))))
   (~ ccb'arg-types))
  (when (c-pointer-like-type? (~ ccb'return-type))
    (cgen-decl (format "static ScmObj ~a = SCM_FALSE;"
                       (ccb-rettype-varname ccb)))))

;; Emit the C function for one <foreign-c-callback>.
;;
;; The function is named (~ ccb'c-name) — the same C-safe name the user
;; gave on the Scheme side.  Its address is exposed to Scheme as a
;; <native-handle> of <c-function-type> type, bound to (~ ccb'scheme-name) in
;; the target module by ffisetup.
(define (emit-callback-fn ccb)
  (let* ([c-name      (~ ccb'c-name)]
         [body-name   (~ ccb'body-name)]
         [arg-vars    (~ ccb'arg-vars)]
         [arg-types   (~ ccb'arg-types)]
         [ret-type    (~ ccb'return-type)]
         [void-ret?   (eq? ret-type <void>)]
         [ret-c       (%type->c-type ret-type)]
         [arg-c-types (map %type->c-type arg-types)]
         [arg-c-names (map (^v (cgen-safe-name-friendly (x->string v)))
                           arg-vars)]
         [proc-var    (ccb-proc-varname ccb)]
         [mod-var     (ccb-mod-varname ccb)]
         [body-name-cstr (cgen-safe-string (symbol->string body-name))])
    ;; Signature
    (cgen-body
     (if (null? arg-vars)
       (format "static ~a ~a(void)" ret-c (ccb-c-fname ccb))
       (format "static ~a ~a(~a)"
               ret-c (ccb-c-fname ccb)
               (join/comma
                (map (^[ct cn] (format "~a ~a" ct cn))
                     arg-c-types arg-c-names)))))
    (cgen-body "{")
    ;; Box each arg into a Scheme object.
    (for-each-with-index
     (^[i atype aname]
       (let1 box-expr
           (if (c-pointer-like-type? atype)
             (%type->box-expr atype aname (ccb-argtype-varname ccb i))
             (%type->box-expr atype aname))
         (cgen-body (format "    ScmObj _scm_arg_~a = ~a;" i box-expr))))
     arg-types arg-c-names)
    ;; Resolve the Scheme procedure (idempotent, MT-safe).
    (cgen-body (format "    SCM_BIND_PROC(~a, ~a, ~a);"
                       proc-var body-name-cstr mod-var))
    ;; Apply, capturing exceptions in the packet.
    (cgen-body "    ScmEvalPacket _pkt;")
    (let1 args-list-expr
        (if (null? arg-vars)
          "SCM_NIL"
          (format "Scm_List(~a, NULL)"
                  (join/comma
                   (map (^i (format "_scm_arg_~a" i))
                        (iota (length arg-vars))))))
      (cgen-body (format "    int _nres = Scm_Apply(~a, ~a, &_pkt);"
                         proc-var args-list-expr)))
    ;; Propagate Scheme-side exceptions.  If the C caller wasn't entered
    ;; via Gauche, this may not have a handler — that's the user's
    ;; responsibility.
    (cgen-body "    if (_nres < 0) Scm_Raise(_pkt.exception, 0);")
    ;; Return.
    (if void-ret?
      (cgen-body "    (void)_nres;"
                 "    return;")
      ;; Check the result type before unboxing
      (let1 unbox (%type->unbox-expr ret-type "_r")
        (cgen-body
         "    ScmObj _r = (_nres > 0) ? _pkt.results[0] : SCM_UNDEFINED;"
         (format "    if (!~a(_r))" (~ ret-type'c-typecheck-name))
         (format "        Scm_Error(\"FFI: callback %s must return a value \
                                     of type %s, but got: %S\", ~a, ~a, _r);"
                 (cgen-safe-string (symbol->string (~ ccb'scheme-name)))
                 (cgen-safe-string (x->string (~ ret-type'name))))
         (format "    return ~a;" unbox))))
    (cgen-body "}")))

;; Setup-code fragment (string) for one callback.  Inserted into the
;; ffisetup body, which has these locals:
;;   target_mod_  : ScmModule*  -- where to Scm_Define the binding
;;   cb_infos_    : ScmObj      -- list of per-callback info, consumed in
;;                                 declaration order; CDR'd here
(define (setup-code-for-ccb ccb)
  (let* ([scm-name   (~ ccb'scheme-name)]
         [c-name     (~ ccb'c-name)]
         [arg-types  (~ ccb'arg-types)]
         [ret-type   (~ ccb'return-type)]
         [mod-var    (ccb-mod-varname ccb)]
         [info-var   #"cb_info_~|c-name|_"]
         [arg-pts-var #"cb_argpts_~|c-name|_"])
    (with-output-to-string
      (^[]
        (format #t "    {\n")
        (format #t "      ~a = target_mod_;\n" mod-var)
        ;; Pull next entry from cb_infos_ list.
        (format #t "      ScmObj ~a = SCM_CAR(cb_infos_); cb_infos_ = SCM_CDR(cb_infos_);\n"
                info-var)
        (format #t "      ScmObj fn_type_ = SCM_CAR(~a);\n" info-var)
        (format #t "      ScmObj ~a_rest = SCM_CDR(~a);\n"
                info-var info-var)
        ;; Return pointee type (always present, may be #f).
        (when (c-pointer-like-type? ret-type)
          (format #t "      ~a = SCM_CAR(~a_rest);\n"
                  (ccb-rettype-varname ccb) info-var))
        (format #t "      ScmObj ~a = SCM_CDR(~a_rest);\n"
                arg-pts-var info-var)
        ;; Per-arg pointee types.  We always advance the list, even for
        ;; non-pointer args, so that ordering stays parallel.
        (for-each-with-index
         (^[i atype]
           (when (c-pointer-like-type? atype)
             (format #t "      ~a = SCM_CAR(~a);\n"
                     (ccb-argtype-varname ccb i) arg-pts-var))
           (format #t "      ~a = SCM_CDR(~a);\n"
                   arg-pts-var arg-pts-var))
         arg-types)
        ;; Bind <name> in the target module to a native handle wrapping
        ;; the C callback's address.  The handle's type is the
        ;; <c-function-type> instance built Scheme-side.
        (format #t "      Scm_Define(target_mod_, SCM_SYMBOL(SCM_INTERN(~a)),\n"
                (cgen-safe-string (symbol->string scm-name)))
        (format #t "                 Scm_MakeNativeHandleSimple((void*)~a, fn_type_));\n"
                (ccb-c-fname ccb))
        (display "    }\n")))))

;; Return a string with the setup code for one FFI function.
;; This is emitted inside ffisetup which takes a ScmDLObj*.
;; Also emits the Scm_Define + Scm_MakeSubrWithTags call that creates the
;; tagged subr and binds it in the target module.  The tags value is consumed
;; from ffisetup's local variable tags_ (a list, one entry per function in
;; order), and target_mod_ is the module passed as argv[4].
(define (setup-code-for-fn cfn)
  (let* ([scm-name  (~ cfn'scheme-name)]
         [c-name    (~ cfn'c-name)]
         [nfixed    (length (~ cfn'arg-types))]
         [optional  (if (~ cfn'variadic?) 1 0)])
    (string-append
     (emit-dlo-lookup c-name scm-name)
     "\n"
     (format "    if (!SCM_NATIVE_HANDLE_P(fptr))\
            \n        Scm_Error(\"FFI setup: symbol ~a not found in library\");"
             c-name)
     "\n"
     (format "    *(void**)&~a = Scm_NativeHandlePtr(SCM_NATIVE_HANDLE(fptr));"
             (ffi-fn-varname c-name))
     "\n"
     ;; Pop the per-function tags alist from tags_ and define the tagged subr.
     (format "      Scm_Define(target_mod_, SCM_SYMBOL(SCM_INTERN(~a)),\
             \n      Scm_MakeSubrWithTags(~a, NULL, ~a, ~a, SCM_INTERN(~a),\
             \n                           SCM_CAR(tags_)));"
             (cgen-safe-string (symbol->string scm-name))
             (ffi-subr-varname c-name)
             nfixed
             optional
             (cgen-safe-string (symbol->string scm-name)))
     "\n"
     "    tags_ = SCM_CDR(tags_);")))

;; Emit the line that reifies one C constant as a Scheme constant
;; (ffisetup body section), e.g.:
;;   Scm_DefineConst(target_mod_, SCM_SYMBOL(sym), SCM_MAKE_INT(MAX_VALUE));
;; The C name is emitted verbatim, so it may be a macro, an enum member,
;; or any other constant expression the included headers make visible.
;; This is also used to define each enumerator of a define-c-enum form.
(define (emit-const-define scheme-name box-expr)
  (format "    Scm_DefineConst(target_mod_, SCM_SYMBOL(~a), ~a);"
          (cgen-cexpr (cgen-literal scheme-name))
          box-expr))

(define (setup-code-for-const ccst)
  (let1 type (~ ccst'type)
    (when (c-pointer-like-type? type)
      (errorf "define-c-constant: ~a: pointer, array and function types \
               are not supported" (~ ccst'scheme-name)))
    (emit-const-define (~ ccst'scheme-name)
                       (%type->box-expr type
                                        (format "(~a)(~a)"
                                                (%type->c-type type)
                                                (~ ccst'c-name))))))

;; C expression boxing one enumerator.  If we know the base type we can
;; emit appropriate boxer.  Othwerise, we check the value's sign at
;; runtime.
(define (%enum-value-cexpr c-name base-type)
  (cond
   [(not base-type)
    (format "((~a) < 0 ? Scm_MakeInteger64((int64_t)(~a)) \
                       : Scm_MakeIntegerU64((uint64_t)(~a)))"
            c-name c-name c-name)]
   [(~ base-type'unsigned?)
    (format "Scm_MakeIntegerU64((uint64_t)(~a))" c-name)]
   [else
    (format "Scm_MakeInteger64((int64_t)(~a))" c-name)]))

;; Emit, into the ffisetup body, the code that defines one enum's
;; enumerators as Scheme constants and conses the (symbol value) pairs
;; onto enums_, for ffi-complete-enums! to fill into the <c-enum-type>.
(define (setup-code-for-cenum cen)
  (define (value-cexpr e)
    (%enum-value-cexpr (cdr e) (c-enum-type-base-type (~ cen'type))))
  (with-output-to-string
    (^[]
      (dolist [e (~ cen'enumerators)]
        (print (emit-const-define (car e) (value-cexpr e))))
      (print "    {")
      (print "      ScmObj es_ = SCM_NIL;")
      ;; Build in reverse so the list comes out in declaration order.
      (dolist [e (reverse (~ cen'enumerators))]
        (format #t "      es_ = Scm_Cons(Scm_List(~a, ~a, NULL), es_);\n"
                (cgen-cexpr (cgen-literal (car e)))
                (value-cexpr e)))
      (print "      enums_ = Scm_Cons(es_, enums_);")
      (print "    }"))))

;;
;; Variable emitters
;;

;; Emit the static variables for one <foreign-c-variable> (decl section).
;; e.g.: static int *ffi_var_my_counter = NULL;
;; A variable of aggregate type is only accessed through the handle, so
;; we don't need a typed pointer to it.
(define (emit-cvar-decls cvar)
  (%check-cvar-type cvar)
  (if (c-aggregate-type? (~ cvar'type))
    (cgen-decl (format "static ScmObj ~a = SCM_FALSE;"
                       (cvar-handle-varname cvar)))
    (cgen-decl (format "static ~a *~a = NULL;"
                       (%type->c-type (~ cvar'type)) (cvar-ptr-varname cvar))))
  (when (%cvar-needs-type? cvar)
    (cgen-decl (format "static ScmObj ~a = SCM_FALSE;"
                       (cvar-type-varname cvar)))))

;; Emit the getter and setter SUBRs for one <foreign-c-variable>.
(define (emit-cvar-subrs cvar)
  (if (c-aggregate-type? (~ cvar'type))
    (emit-aggregate-cvar-subrs cvar)
    (emit-scalar-cvar-subrs cvar)))

;; Returns C code to raise an error if the variable isn't set up yet.
;; NAME-LIT is a C string literal of the Scheme name.  It is passed as an
;; argument of Scm_Error, not in the format string, for the name may
;; contain '%'.
(define (cvar-guard-code not-ready-cexpr name-lit)
  (format "    if (~a)\
         \n        Scm_Error(\"FFI: %s is not initialized; \
                             call with-ffi first\", ~a);"
          not-ready-cexpr name-lit))

;; A NULL <c-string> is mapped to #f, both ways.
(define (emit-scalar-cvar-subrs cvar)
  (let* ([type     (~ cvar'type)]
         [ptr-var  (cvar-ptr-varname cvar)]
         [name-lit (cgen-safe-string (symbol->string (~ cvar'scheme-name)))]
         [cstring? (eq? type <c-string>)]
         [type-var (and (c-pointer-like-type? type) (cvar-type-varname cvar))]
         [guard    (cvar-guard-code #"~ptr-var == NULL" name-lit)])
    ;; Getter
    (cgen-body
     (format "static ScmObj ~a(ScmObj *args SCM_UNUSED, int nargs SCM_UNUSED, void *data SCM_UNUSED)"
             (cvar-getter-fname cvar))
     "{"
     guard)
    (when cstring?
      (cgen-body (format "    if (*~a == NULL) return SCM_FALSE;" ptr-var)))
    (cgen-body (format "    return ~a;"
                       (%type->box-expr type (format "(*~a)" ptr-var) type-var))
               "}")
    ;; Setter
    (cgen-body
     (format "static ScmObj ~a(ScmObj *args, int nargs SCM_UNUSED, void *data SCM_UNUSED)"
             (cvar-setter-fname cvar))
     "{"
     guard
     "    ScmObj v_ = args[0];")
    (when cstring?
      (cgen-body
       (format "    if (SCM_FALSEP(v_)) { *~a = NULL; return SCM_UNDEFINED; }"
               ptr-var)))
    (cgen-body
     (format "    if (!~a(v_))" (~ type'c-typecheck-name))
     (format "        Scm_Error(\"FFI: %s: value of type %s required, but got: %S\", ~a, ~a, v_);"
             name-lit (cgen-safe-string (x->string (~ type'name))))
     (format "    *~a = ~a;" ptr-var (%type->unbox-expr type "v_"))
     "    return SCM_UNDEFINED;"
     "}")))

;; A variable of aggregate type is read as the native handle referring to
;; its storage, made once in ffisetup.  Setting is not supported yet.
(define (emit-aggregate-cvar-subrs cvar)
  (let* ([handle-var (cvar-handle-varname cvar)]
         [name-lit (cgen-safe-string (symbol->string (~ cvar'scheme-name)))]
         [guard (cvar-guard-code #"SCM_FALSEP(~handle-var)" name-lit)])
    ;; Getter
    (cgen-body
     (format "static ScmObj ~a(ScmObj *args SCM_UNUSED, int nargs SCM_UNUSED, void *data SCM_UNUSED)"
             (cvar-getter-fname cvar))
     "{"
     guard
     #"    return ~handle-var;"
     "}")
    ;; Setter
    (cgen-body
     (format "static ScmObj ~a(ScmObj *args SCM_UNUSED, int nargs SCM_UNUSED, void *data SCM_UNUSED)"
             (cvar-setter-fname cvar))
     "{"
     guard
     (format "    Scm_Error(\"FFI: %s: set! to a variable of aggregate type %s \
                             is not supported yet\", ~a, ~a);"
             name-lit
             (cgen-safe-string (x->string (~ cvar'type'name))))
     "    return SCM_UNDEFINED;"
     "}")))

;; Return a string of setup code to look up the C symbol C-NAME in dlo,
;; setting fptr.  SCM-NAME is the Scheme name, used in the error message.
;; with-ffi may be given #f instead of a dlobj, when the forms only need
;; the headers; such forms can't refer to C functions or variables.
(define (emit-dlo-lookup c-name scm-name)
  (format "    if (dlo == NULL)\
         \n        Scm_Error(\"FFI: %s needs a C symbol, but with-ffi is given #f \
                             instead of a dynamically loaded object\", ~a);\
         \n    fptr = Scm_DLOGetEntryAddress(dlo, SCM_STRING(SCM_MAKE_STR(~a)), SCM_FALSE);"
          (cgen-safe-string (symbol->string scm-name))
          (cgen-safe-string #"_~c-name")))

;; Return a string with the setup code for one variable, emitted inside
;; ffisetup: locate the variable in the dlobj, and bind the accessors in
;; the target module.
(define (setup-code-for-var cvar)
  (let ([c-name (~ cvar'c-name)]
        [define-subr
          (^[name fname nargs]
            (format "    Scm_Define(target_mod_, SCM_SYMBOL(SCM_INTERN(~a)),\
                   \n               Scm_MakeSubr(~a, NULL, ~a, 0, SCM_INTERN(~a)));"
                    (cgen-safe-string (symbol->string name))
                    fname nargs
                    (cgen-safe-string (symbol->string name))))])
    (string-join
     (list
      (emit-dlo-lookup c-name (~ cvar'scheme-name))
      (format "    if (!SCM_NATIVE_HANDLE_P(fptr))\
             \n        Scm_Error(\"FFI setup: symbol ~a not found in library\");"
              c-name)
      (if (c-aggregate-type? (~ cvar'type))
        (format "    ~a = Scm_MakeNativeHandleSimple(\
                       Scm_NativeHandlePtr(SCM_NATIVE_HANDLE(fptr)), ~a);"
                (cvar-handle-varname cvar) (cvar-type-varname cvar))
        (format "    ~a = Scm_NativeHandlePtr(SCM_NATIVE_HANDLE(fptr));"
                (cvar-ptr-varname cvar)))
      (define-subr (~ cvar'getter-name) (cvar-getter-fname cvar) 0)
      (define-subr (~ cvar'setter-name) (cvar-setter-fname cvar) 1))
     "\n")))

;;;
;;; Generate C code from a list of <foreign-c-function> instances.
;;;

;; C-NAME-PREFIX is prepended to every C identifier the unit defines.  The
;; :stub subsystem gets its own DSO per with-ffi form and leaves it empty;
;; the :aot subsystem passes a per-unit prefix, since all the forms of a
;; source file end up in one C file.
;; SETUP-SCM-NAME is the name the setup procedure is bound to, in the module
;; that is current when the unit's init code runs.  The :stub subsystem loads
;; one DSO per with-ffi form and can use the plain name; the :aot subsystem
;; puts every form of a source file in one module, so it passes a unique one.
(define (generate-ffi-c-code-unit cdef-instances c-headers
                                  :key (c-name-prefix "")
                                       (setup-scm-name "ffisetup"))
  (define unit-name (symbol->string (gensym "ffi")))
  (define cfn-instances
    (filter (cut is-a? <> <foreign-c-function>) cdef-instances))
  (define ccb-instances
    (filter (cut is-a? <> <foreign-c-callback>) cdef-instances))
  (define ccst-instances
    (filter (cut is-a? <> <foreign-c-constant>) cdef-instances))
  (define cenum-instances
    (filter (cut is-a? <> <foreign-c-enum>) cdef-instances))
  (define cvar-instances
    (filter (cut is-a? <> <foreign-c-variable>) cdef-instances))
  ;; Variables of pointer types need the type to box the value, and those
  ;; of aggregate types need it to make the handle.  Their types follow
  ;; those of pointer-return-cfns in ffisetup's argv[1].
  (define typed-cvars (filter %cvar-needs-type? cvar-instances))
  (define unit
    (make <cgen-unit>
      :name unit-name
      :preamble
      (list "/* Generated by gauche.ffi.stubgen.  Do not edit. */")
      :init-name unit-name))
  ;; Collect functions that return a <c-pointer-type> — they need a static ScmObj
  ;; variable to hold the type object for use in boxing the return value.
  (define pointer-return-cfns
    (filter (^[cfn] (c-pointer-like-type? (~ cfn'return-type))) cfn-instances))
  ;; Collect variadic functions — they need extra static ScmObj variables for
  ;; the sub-stub generation machinery.
  (define variadic-cfns
    (filter (^[cfn] (~ cfn'variadic?)) cfn-instances))
  (parameterize ([cgen-current-unit unit]
                 [ffi-c-name-prefix c-name-prefix])
    (cgen-decl "#include <gauche.h>")
    ;; Guarded: the :aot subsystem may render more than one unit into a
    ;; single C file.
    (cgen-decl #"#ifndef SCM_STUBGEN_MAX_VARIADIC_ARGS"
               #"#define SCM_STUBGEN_MAX_VARIADIC_ARGS ~*max-variadic-args*"
               #"#endif")
    (when (pair? variadic-cfns)
      (emit-vararg-unboxer-decl))
    (dolist [hdr c-headers]
      (cgen-decl #"#include <~|hdr|>"))

    (for-each emit-fn-ptr-decl cfn-instances)

    ;; Static type variables for functions that return a <c-pointer-type>.
    ;; Populated during ffisetup; used in the boxer call.
    (dolist [cfn pointer-return-cfns]
      (cgen-decl (format "static ScmObj ~a = SCM_FALSE;" (ffi-rettype-varname cfn))))

    ;; Static variables for variadic functions: sub-stub cache table,
    ;; fixed arg types list, and return type — all populated during ffisetup
    ;; and used by the float dispatch path at call time.
    (dolist [cfn variadic-cfns]
      (cgen-decl
       #"static ScmObj ~(ffi-substub-table-varname cfn) = SCM_FALSE;"
       #"static ScmObj ~(ffi-substub-argtypes-varname cfn) = SCM_FALSE;"
       #"static ScmObj ~(ffi-substub-rettype-varname cfn) = SCM_FALSE;"
       #"static ScmInternalMutex ~(ffi-substub-mutex-varname cfn);")
      (cgen-init
       #"   SCM_INTERNAL_MUTEX_INIT(~(ffi-substub-mutex-varname cfn));"))

    ;; Per-callback statics.
    (for-each emit-callback-decls ccb-instances)
    ;; Per-variable statics.
    (for-each emit-cvar-decls cvar-instances)

    (cgen-body "")
    (for-each emit-subr-body cfn-instances)
    (for-each emit-callback-fn ccb-instances)
    (for-each emit-cvar-subrs cvar-instances)

    ;; FFI setup function (body section) — called by compile-and-link-ffi-stub.
    ;;   argv[0] = DLObj
    ;;   argv[1] = list of return-type ScmObjs for pointer-returning functions,
    ;;             followed by the types of pointer-typed and aggregate-typed
    ;;             variables
    ;;   argv[2] = list of (fixed-arg-types . ret-type) for variadic functions
    ;;   argv[3] = list of callback infos (one per callback)
    ;;   argv[4] = target module (where to Scm_Define each function)
    ;;   argv[5] = list of procedure tags (one per function)
    (cgen-body ""
               #"static ScmObj ~(ffi-setup-fname)(ScmObj *argv, int argc, void *data SCM_UNUSED)"
               "{"
               "    SCM_ASSERT(argc == 6);"
               "    ScmObj dlobj = argv[0];"
               "    SCM_ASSERT(SCM_FALSEP(dlobj) || SCM_DLOBJP(dlobj));"
               "    ScmDLObj *dlo SCM_UNUSED ="
               "        SCM_FALSEP(dlobj)? NULL : SCM_DLOBJ(dlobj);"
               "    ScmObj fptr SCM_UNUSED;"
               "    ScmModule *target_mod_ = SCM_MODULE(argv[4]);"
               "    ScmObj enums_ = SCM_NIL;")
    (when (or (pair? pointer-return-cfns) (pair? typed-cvars))
      (cgen-body "    ScmObj types = argv[1];"))
    (when (pair? variadic-cfns)
      (cgen-body "    ScmObj var_infos_ = argv[2];"))
    (when (pair? ccb-instances)
      (cgen-body "    ScmObj cb_infos_ = argv[3];"))
    (when (pair? cfn-instances)
      (cgen-body "    ScmObj tags_ = argv[5];"))
    (dolist [cfn cfn-instances]
      (cgen-body (setup-code-for-fn cfn)))
    ;; Populate per-function return-type variables from the types list.
    (dolist [cfn pointer-return-cfns]
      (cgen-body (format "    ~a = SCM_CAR(types); types = SCM_CDR(types);"
                         (ffi-rettype-varname cfn))))
    (dolist [cvar typed-cvars]
      (cgen-body (format "    ~a = SCM_CAR(types); types = SCM_CDR(types);"
                         (cvar-type-varname cvar))))
    ;; Locate each variable and bind its accessors.
    (dolist [cvar cvar-instances]
      (cgen-body (setup-code-for-var cvar)))
    ;; Populate per-variadic-function argtypes/rettype variables.
    ;; var_infos_ is a list of (fixed-arg-types . ret-type) pairs.
    (dolist [cfn variadic-cfns]
      (cgen-body
       #"    { ScmObj vi_ ="
       #"         SCM_CAR(var_infos_); var_infos_ = SCM_CDR(var_infos_);"
       #"      ~(ffi-substub-argtypes-varname cfn) = SCM_CAR(vi_);"
       #"      ~(ffi-substub-rettype-varname cfn) = SCM_CDR(vi_); }"))
    ;; Populate per-callback statics and bind <name> in the target module.
    (dolist [ccb ccb-instances]
      (cgen-body (setup-code-for-ccb ccb)))
    ;; Bind each C constant in the target module.
    (dolist [ccst ccst-instances]
      (cgen-body (setup-code-for-const ccst)))
    ;; Bind each enumerator, and collect the (symbol value) pairs so that
    ;; the Scheme side can build the <c-enum-type> instances.
    (dolist [cen cenum-instances]
      (cgen-body (setup-code-for-cenum cen)))
    (cgen-body "    return Scm_Reverse(enums_);"
               "}")

    (cgen-init "    Scm_Define(SCM_CURRENT_MODULE(),"
               #"               SCM_SYMBOL(SCM_INTERN(~(cgen-safe-string setup-scm-name))),"
               #"               Scm_MakeSubr(~(ffi-setup-fname), NULL, 6, 0, SCM_FALSE));")
    )
  ;; Return unit
  unit)
