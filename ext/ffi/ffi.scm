;;;
;;; gauche.ffi - Foreign function interface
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

(define-module gauche.ffi
  (use util.match)
  (use gauche.native-type)
  (use gauche.cgen.unit :only (cgen-safe-name-friendly))
  (export with-ffi
          dlopen
          default-ffi-subsystem
          ffi-subsystem-available?
          define-c-function
          define-c-callback
          define-c-constant
          define-c-enum
          define-c-variable
          foreign-function-info

          native-alloc
          native-array-alloc
          native-free
          <FILE*>
          port->FILE*
          close-FILE*))
(select-module gauche.ffi)

;; API
;;  dynamic-load provides necessary functionality, but this is
;;  convenient for FFI use.
(define (dlopen dsoname :key (paths (dynamic-load-paths))
                             (versions '()))
  (dynamic-load dsoname :paths paths :versions versions
                :error-if-not-found #t
                :init-function #f))

;; API
(define (foreign-function-info proc)
  (and (procedure? proc)
       (assq-ref ((with-module gauche.internal %procedure-tags-alist) proc)
                 'foreign-function-tag)))

;; FFI syntax
;;
;;  We'll have multiple FFI backends, but this high-level module
;;  hides the underlying implementation.
;;
;;  All FFI definitions must be enclosed by `with-ffi` form, which sets
;;  up the enviornment to define FFI functions
;;
;;   (with-ffi <dlobj> (<option> ...)
;;     <body> ...)
;;
;;  <dlobj> is an expression that yields #<dlobj>, e.g. call to 'dynamic-load'.
;;
;;  The list of <option>s is for future extension.  Currently it should be
;;  an empty list.  (:subsystem :native) selects the native FFI backend.
;;
;;  What follows are <body> just like let body.  In it, you can use
;;  define-c-function form at the toplevel.
;;
;;  Foreign function can be defined as follows:
;;
;;   (define-c-function <name>
;;     <arglist> <rettype>)
;;
;;  <name> is an identifier that must match the exported function name
;;  in the <dlobj>.
;;
;;  <arglist> and <rettype> are evaluated expressions.  <arglist> must yield
;;  a list of typespecs, and <rettype> must yield a typespec.  A typespec is
;;  either a native-type signature symbol/S-expr (resolved via native-type)
;;  or a <native-type> instance directly.
;;
;;   (define-c-function mylib-init '(int (.array c-string)) 'int)
;;
;;   (define-c-function mylib-init `(,<c-int> ,(make-c-array-type <c-string>)) <c-int>)
;;
;;  If <name> is prefixed with '%', it is removed to derive C function name.
;;  It allows to define a Scheme "wrapper" function on top of FFI C function
;;  with the sanem name (the wrapper function calls %-named FFI function).
;;
;;  You can also define a C function that can be called back from C
;;  program to evaluate Scheme expressions.
;;
;;    (define-c-callback <name> ((<var> <type>) ...) <rettype>
;;      <body> ...)
;;
;;  <arglist> must be a literal list of (<var> <type>) pairs.  <var> is
;;  an identifier visible in <body>; <type> is an expression evaluated
;;  at runtime that should yield a value such that (native-type <type>)
;;  yields a native type.
;;
;;  <rettype> is also evaluated, and should yield a value such that
;;  (native-type <rettype>) yields a native type.
;;
;;  This binds a native handle with a function type to <name>.  The
;;  handle can be passed to a foreign function expecting a function
;;  pointer.
;;
;;  A C constant---typically a #define'd value, but an enum member works
;;  as well---can be reified as a Scheme constant:
;;
;;    (define-c-constant <name> [<type>])
;;
;;  <name> is translated to the C identifier by the same rule as
;;  define-c-function.  The header that defines it must be listed in the
;;  :c-headers option of with-ffi.
;;
;;  <type> is an evaluated expression yielding a typespec, and tells how
;;  the C value is boxed.  It defaults to <fixnum>.  Integral types,
;;  <c-char>, <c-bool>, <c-string>, flonum types and enum types are
;;  supported.  Pointer, array, function, struct and union types, as well
;;  as <ScmObj>, are not.
;;
;;  With the :stub subsystem, the values are taken by compiling a stub
;;  with the C compiler.  With the :native subsystem, the headers are
;;  preprocessed by the C preprocessor (same one with which Gauche is
;;  compiled; see gauche-config) and parsed by lang.c at load time.
;;  If lang.c can't parse the headers, use (:subsystem :stub) instead.
;;
;;  A C enum can be reified as a whole:
;;
;;    (define-c-enum <enum-set-name> (<name> ...) [<base-type>])
;;    (define-c-enum (<enum-set-name> <c-tag>) (<name> ...) [<base-type>])
;;
;;  Each <name> is bound as a Scheme constant, just as define-c-constant
;;  does, and <enum-set-name> is bound to the <c-enum-type> native type that
;;  collects them.  Use c-enum-value and c-enum-symbol to convert between
;;  the enumerator symbols and their values.
;;
;;  In the first form the C tag is derived from <enum-set-name> by the
;;  same name translation.  The second form gives the tag separately,
;;  either as a symbol, or as #f for an anonymous enum.
;;
;;  <base-type> is an evaluated expression yielding a typespec; it fixes
;;  the enum's size and alignment.  It must match how the compiler handles
;;  the enum.  If no explicit <base-type> is given, we use
;;  `gauche.native-type#default-c-enum-base-type`.
;;
;;  A global C variable exported from <dlobj> can be accessed as if it
;;  were a Scheme variable:
;;
;;    (define-c-variable <name> <type>)
;;
;;  <name> is translated to the C identifier by the same rule as
;;  define-c-function.  In Scheme world, it is bound to an identifier
;;  maco, so that <name> can be used as if it is a variable.
;;  Under the hood, the macro expands into calls of a getter and a setter
;;  procedure.
;;
;;  <type> is an evaluated expression yielding a typespec.  It must
;;  match the C type of the variable.
;;  Pointer types are allowed; function types are not.  A NULL <c-string>
;;  is read as #f, and setting #f stores NULL.
;;  A variable of array, struct or union type is read as a native handle
;;  that refers to the variable's storage, bounded by the type's size;
;;  set! to such a variable is not supported yet.
;;

;;;
;;; Classes to handle foreign declaratoins.
;;;

;; The with-*-ffi macros expands define-c-function etc. into an expression
;; building an instance of these classes, e.g. (make <foreign-c-function> ...).
;; Note that they are evaluated at runtime, so the isntances are not
;; available at the macro-expansion time.

(define-class <foreign-c-function> ()
  ((scheme-name  :init-keyword :scheme-name)  ; symbol
   (c-name       :init-keyword :c-name)       ; string, C-safe function name
   (arg-types    :init-keyword :arg-types)    ; list of types (fixed args)
   (return-type  :init-keyword :return-type)  ; native-type
   (variadic?    :init-keyword :variadic?     ; #t when arg-types ends with '...
                 :init-value #f)
   (tag-info     :init-keyword :tag-info)     ; info to be tagged
   ))

(define-class <foreign-c-callback> ()
  ((scheme-name  :init-keyword :scheme-name)
   (c-name       :init-keyword :c-name)
   (body-name    :init-keyword :body-name)    ; symbol naming the Scheme proc
   (arg-vars     :init-keyword :arg-vars)     ; (symbol ...)
   (arg-types    :init-keyword :arg-types)    ; (<native-type> ...)
   (return-type  :init-keyword :return-type)  ; native-type
   ))

(define-class <foreign-c-constant> ()
  ((scheme-name  :init-keyword :scheme-name)  ; symbol
   (c-name       :init-keyword :c-name)       ; string, C-safe name
   (type         :init-keyword :type)         ; <native-type>
   ))

(define-class <foreign-c-variable> ()
  ((scheme-name  :init-keyword :scheme-name)  ; symbol
   (c-name       :init-keyword :c-name)       ; string, C-safe name
   (type         :init-keyword :type)         ; <native-type>
   (getter-name  :init-keyword :getter-name)  ; symbol naming the getter
   (setter-name  :init-keyword :setter-name)  ; symbol naming the setter
   ))

(define-class <foreign-c-enum> ()
  ((scheme-name  :init-keyword :scheme-name)  ; symbol, bound to the <c-enum-type>
   (tag          :init-keyword :tag)          ; symbol or #f (anonymous)
   (enumerators  :init-keyword :enumerators)  ; ((scheme-name . c-name) ...)
   (type         :init-keyword :type)         ; the (incomplete) <c-enum-type>
   ))

;; A helper class to manage code fragments passed to subsystem macros
;; The instances are created during macro expansion.

(define-class <cdef-spec> ()
  ((name :init-keyword :name)
   (kind :init-keyword :kind)  ; :function, :callback, :constant, :enum
                               ;  or :variable
   (expr :init-keyword :expr)  ; S-expr to create <foreign-*> class
   (body-name :init-keyword :body-name)  ; for callbacks, keep body name
   (enum-type-expr :init-keyword :enum-type-expr) ; (make-c-enum-type ...)
   (enumerators :init-keyword :enumerators    ; for enums, Scheme names of
                :init-value '())              ;  the enumerators
   (getter-name :init-keyword :getter-name)   ; for variables, names of
   (setter-name :init-keyword :setter-name)   ;  the accessor procedures
   ))

;; utility
(define (of-kind? spec kind) (eq? (~ spec'kind) kind))

;; Resolve a typespec to a <native-type> instance at runtime.
;; Reference to this procedure is inserted by macro expander.
;; A typespec is either a <native-type> instance (returned as-is), <top>
;;  (a synonym of <ScmObj>), (<?> <c-string>) (a synonym of <c-string?>),
;;  or a native-type signature.
(define (%resolve-typespec spec)
  (cond [(is-a? spec <native-type>) spec]
        [(eq? spec <top>) <ScmObj>]
        [(is-a? spec <?>)
         (if (eq? (~ spec'primary-type) <c-string>)
           <c-string?>
           (error "Nullable type is only supported for <c-string>, but got:"
                  spec))]
        [else (native-type spec)]))

;; Derive the C identifier from the Scheme name.  A leading '%' is
;; dropped, so that a Scheme wrapper can bear the unprefixed name.
(define (%ffi-c-name name)
  (cgen-safe-name-friendly (regexp-replace #/^%/ (x->string name) "")))

;; Parse a define-c-function arg-types list.  The list may end with the
;; symbol '... to designate a variadic C function (the same convention as
;; make-c-function-type).  Returns two values:
;;   1. list of fixed arg type specs (for map %resolve-typespec)
;;   2. boolean: #t if variadic
(define (%parse-ffi-arg-types specs)
  (if (and (pair? specs) (eq? (last specs) '...))
    (values (drop-right specs 1) #t)
    (values specs #f)))

;; Called by the subsystems at runtime, to reject the variable types
;; define-c-variable can't have.
(define (%check-cvar-type cvar)
  (let1 type (~ cvar'type)
    (when (c-function-type? type)
      (errorf "define-c-variable: ~a: variable can't have a function type"
              (~ cvar'scheme-name)))
    (when (eq? type <void>)
      (errorf "define-c-variable: ~a: variable can't be void"
              (~ cvar'scheme-name)))
    (when (and (c-struct/union-type? type)
               (not (c-struct/union-type-complete? type)))
      (errorf "define-c-variable: ~a: variable can't have an incomplete \
               type ~a" (~ cvar'scheme-name) (~ type'name)))))

;; Whether the generated code of :stub and :aot subsystems needs the type
;; of the variable at runtime, to box the value (pointer types) or to make
;; the handle (aggregate types).  Such types are passed to ffisetup.
(define (%cvar-needs-type? cvar)
  (let1 type (~ cvar'type)
    (or (c-pointer-like-type? type)
        (c-aggregate-type? type))))

;; Called by the subsystem macros.  Returns a form that binds the name of
;; a define-c-variable to an identifier macro, which turns a reference
;; into a call of the getter, and set! into a call of the setter.
;; R is the renamer of the subsystem macro.
;;
;; The accessors are bound by the subsystem in the with-ffi form's module,
;; under the names (~ spec'getter-name) and (~ spec'setter-name).  The
;; transformer renames them with its own renamer, so that they refer to
;; that module even when the macro is imported and used elsewhere.
;;
;; RAW-DEFINE-SYNTAX? is #f for :stub subsystem and #t for :aot subsystem.
;; If it is #t, it inserts the bare symbol define-syntax rather than
;; renamed one, so that precomp's handler can see it.
(define (%cvar-macro-definition spec r raw-define-syntax?)
  (assume (of-kind? spec :variable))
  ;; NB: The symbols given to the transformer's renamer are inserted with
  ;; unquote, so that they stay as plain symbols.
  (quasirename r
    `(,(if raw-define-syntax? 'define-syntax (r 'define-syntax))
      ,(~ spec'name)
      (make-id-transformer
       (er-macro-transformer
        (^[f rename compare]
          (if (and (pair? f) (compare (rename ','set!) (car f)))
            (list (rename ',(~ spec'setter-name)) (caddr f))
            (list (rename ',(~ spec'getter-name))))))))))

;;;
;;; Susbsystem selection
;;;

;; API
(define (ffi-subsystem-available? kw)
  (case kw
    [(:stub :aot) #t]
    [(:native) (boolean (#/^x86_64-.*/ (gauche-architecture)))]
    [else (error "Unrecognized FFI subsystem:" kw)]))

;; API
(define default-ffi-subsystem
  (make-parameter
   (if (ffi-subsystem-available? :native)
     :native
     :stub)))

;;;
;;; Syntax
;;;

(define-syntax define-c-function
  (syntax-rules ()
    [(_ . _)
     (syntax-error "define-c-function used outside with-ffi")]))

(define-syntax define-c-callback
  (syntax-rules ()
    [(_ . _)
     (syntax-error "define-c-callback used outside with-ffi")]))

(define-syntax define-c-constant
  (syntax-rules ()
    [(_ . _)
     (syntax-error "define-c-constant used outside with-ffi")]))

(define-syntax define-c-enum
  (syntax-rules ()
    [(_ . _)
     (syntax-error "define-c-enum used outside with-ffi")]))

(define-syntax define-c-variable
  (syntax-rules ()
    [(_ . _)
     (syntax-error "define-c-variable used outside with-ffi")]))

(autoload gauche.ffi.stub    (:macro with-stub-ffi))
(autoload gauche.ffi.aot     (:macro with-aot-ffi))
(autoload gauche.ffi.native  (:macro with-native-ffi))
(autoload gauche.ffi.ffiaux  native-alloc native-array-alloc native-free
                             <FILE*> port->FILE* close-FILE*)

(define-syntax with-ffi
  (er-macro-transformer
   (^[f r c]
     (match f
       [(_ dlo-expr options . body)
        ;; Variable dlo-var is bound to the result of dlo-expr
        ;; in the expaneded with-*-ffi macros.
        (define dlo-var (gensym "dlo-"))
        ;; Chain scheme procedure definitions for c-callback body
        ;; procedure.
        ;;   (define <body-name> (lambda <vars> <body> ...))
        (define ccb-defines '())

        (define ids (list (r'define-c-function)
                          (r'define-c-callback)
                          (r'define-c-constant)
                          (r'define-c-enum)
                          (r'define-c-variable)))
        ;; cdefs - define-c-* forms, unwrap-syntaxed
        ;; extra-forms - other than those
        (define-values [cdefs extra-forms]
          (receive [cdefs extra-forms]
              (partition (^[form] (and (pair? form)
                                       (member (r (car form)) ids c)
                                       (pair? (cdr form))))
                         body)
            (values (map unwrap-syntax cdefs) extra-forms)))

        ;; Check validity of options list
        (define opts
          (rlet1 xs (unwrap-syntax options)
            (unless (and (list? xs)
                         (even? (length xs))
                         (every (^p (keyword? (car p))) (slices xs 2)))
              (error "with-ffi option must be a keyword-value list, but got:"
                     xs))))

        ;; Determine which subsystem to use.  This has to be defined
        ;; before we create cdef-specs.
        (define subsystem
          (cond [(get-keyword :subsystem opts #f)]
                [((with-module gauche.internal precompiling?)) :aot]
                [else (default-ffi-subsystem)]))

        ;; cfn-specs is ((name . cfn-expr) ...), where name is a symbol
        ;; name of cfn, and cfn-expr is (make <foreivn-c-function> ...)
        ;; constructed above.  The subsystem macro should rearrange
        ;; cfn-specs so that cfn-expr is evaluated in proper context.
        (define cdef-specs
          (map (^[cdef]
                 (define (cdef-name form)
                   (match form
                     [('define-c-enum (name _) . _) name]
                     [(_ name . _) name]))
                 (define (make-spec kind expr . args)
                   (apply make <cdef-spec> :name (cdef-name cdef)
                          :kind kind :expr expr args))
                 (ecase (car cdef) ; forms are already unwrapped
                   [(define-c-function)
                    (make-spec :function (make-cfn-expr cdef))]
                   [(define-c-callback)
                    ;; body-name needs to be interned
                    (let1 body-name
                        (string->symbol
                         (symbol->string (gensym "%c-callback-body-")))
                      (make-spec :callback (make-ccb-expr cdef body-name)
                                 :body-name body-name))]
                   [(define-c-constant)
                    (make-spec :constant (make-ccst-expr cdef))]
                   [(define-c-enum)
                    (make-spec :enum (make-cenum-expr cdef)
                               :enum-type-expr (make-cenum-type-expr cdef)
                               :enumerators (cenum-scheme-names cdef))]
                   [(define-c-variable)
                    ;; accessor names need to be interned, for the stub
                    ;; binds them by name.
                    (let ([getter-name (string->symbol
                                        (symbol->string
                                         (gensym "%c-variable-get-")))]
                          [setter-name (string->symbol
                                        (symbol->string
                                         (gensym "%c-variable-set-")))])
                      (make-spec :variable
                                 (make-cvar-expr cdef getter-name setter-name)
                                 :getter-name getter-name
                                 :setter-name setter-name))]))
               (reverse cdefs)))

        ;; For each define-c-function form, build a runtime
        ;; (make <foreign-c-function> ...) expression.
        ;; define-c-function arg-types may end with '... to mark a variadic
        ;; C function (same convention as make-c-function-type).
        ;; Example: (define-c-function printf '(c-string ...) 'int)
        (define (make-cfn-expr cfn-form)
          (match cfn-form
            [(_ name arg-types-expr rettype-expr)
             (define c-name (%ffi-c-name name))
             (quasirename r
               `(receive (arg-types* variadic?*)
                    (%parse-ffi-arg-types ,arg-types-expr)
                  (let ([atypes (map %resolve-typespec arg-types*)]
                        [rtype (%resolve-typespec ,rettype-expr)])
                    (make <foreign-c-function>
                      :scheme-name ',name
                      :c-name ',c-name
                      :arg-types atypes
                      :return-type rtype
                      :variadic? variadic?*
                      :tag-info `((foreign-function-tag
                                   ;; The :aot subsystem evaluates this at
                                   ;; macro-expansion time, where the dlobj
                                   ;; doesn't exist yet.
                                   :dlobj ,(and ,dlo-var (~ ,dlo-var'path))
                                   :subsystem ,',subsystem
                                   :argtypes ,(map native-type->signature atypes)
                                   :rettype ,(native-type->signature rtype)))))))]))
        ;; For each define-c-callback form, build a runtime
        ;; (make <foreign-c-callback> ...) expression.
        ;; We also generate a definition of Scheme-side procedure
        ;; which will be bound to body-name.
        (define (make-ccb-expr ccb-form body-name)
          (match ccb-form
            [(_ name ((vars type-exprs) ...) rettype-expr . body)
             (unless (every symbol? vars)
               (error "define-c-callback: arglist vars must be identifiers:"
                      vars))
             (push! ccb-defines
                    (quasirename r
                      `(define ,body-name (lambda ,vars ,@body))))
             (quasirename r
               `(let ([atypes (list ,@(map (^t (quasirename r
                                                 `(%resolve-typespec ,t)))
                                           type-exprs))]
                      [rtype (%resolve-typespec ,rettype-expr)])
                  (make <foreign-c-callback>
                    :scheme-name ',name
                    :c-name ,(cgen-safe-name-friendly (x->string name))
                    :body-name ',body-name
                    :arg-vars ',vars
                    :arg-types atypes
                    :return-type rtype)))]
            [_ (error "Malformed define-c-callback form:" ccb-form)]))

        ;; For each define-c-constant form, build a runtime
        ;; (make <foreign-c-constant> ...) expression.  The type is
        ;; optional and defaults to <fixnum>.
        ;; Example: (define-c-constant MAX-VALUE)
        (define (make-ccst-expr ccst-form)
          (match ccst-form
            [(_ name . type-expr?)
             (unless (symbol? name)
               (error "define-c-constant: name must be an identifier:" name))
             (let1 type-expr (match type-expr?
                               [() (quasirename r `<fixnum>)]
                               [(type-expr) type-expr]
                               [_ (error "Malformed define-c-constant form:"
                                         ccst-form)])
               (quasirename r
                 `(make <foreign-c-constant>
                    :scheme-name ',name
                    :c-name ',(%ffi-c-name name)
                    :type (%resolve-typespec ,type-expr))))]))

        ;; For each define-c-variable form, build a runtime
        ;; (make <foreign-c-variable> ...) expression.  Unlike
        ;; define-c-constant, the type is required, since it must match
        ;; the C variable's storage.
        (define (make-cvar-expr cvar-form getter-name setter-name)
          (match cvar-form
            [(_ name type-expr)
             (unless (symbol? name)
               (error "define-c-variable: name must be an identifier:" name))
             (quasirename r
               `(make <foreign-c-variable>
                  :scheme-name ',name
                  :c-name ',(%ffi-c-name name)
                  :type (%resolve-typespec ,type-expr)
                  :getter-name ',getter-name
                  :setter-name ',setter-name))]
            [_ (error "Malformed define-c-variable form \
                       (name and type required):" cvar-form)]))

        ;; Parse a define-c-enum form.
        ;;   (define-c-enum <name> (<e> ...) [<base-type>])
        ;;   (define-c-enum (<name> <tag>) (<e> ...) [<base-type>])
        ;; When the tag isn't given, it is derived from <name> by the
        ;; same name translation as the enumerators.  An explicit tag is
        ;; used verbatim, and #f makes the enum anonymous.
        ;; Returns four values: the Scheme name the enum set is bound to,
        ;; the C tag, the enumerators as ((scheme-name . c-name) ...), and
        ;; the base type expression, or #f when the form omits it.
        (define (parse-cenum-form cenum-form)
          (match cenum-form
            [(_ head (enumerators ...) . base-type?)
             (receive (name tag)
                 (match head
                   [(? symbol? name)
                    (values name (string->symbol (%ffi-c-name name)))]
                   [((? symbol? name) (? symbol? tag)) (values name tag)]
                   [((? symbol? name) #f) (values name #f)]
                   [_ (error "define-c-enum: malformed name and tag:" head)])
               (unless (every symbol? enumerators)
                 (error "define-c-enum: enumerators must be identifiers:"
                        enumerators))
               (values name tag
                       (map (^e (cons e (%ffi-c-name e))) enumerators)
                       (match base-type?
                         [() #f]
                         [(e) e]
                         [_ (error "Malformed define-c-enum form:"
                                   cenum-form)])))]
            [_ (error "Malformed define-c-enum form:" cenum-form)]))

        ;; Scheme names of the enumerators of a define-c-enum form.  The
        ;; :native subsystem needs them to emit provisional bindings.
        (define (cenum-scheme-names cenum-form)
          (receive (name tag enumerators base-type-expr)
              (parse-cenum-form cenum-form)
            (map car enumerators)))

        ;; Creates an expression that builds the enum's <c-enum-type>.  The subsystem
        ;; macro binds <name> to its value ahead of the cdef instances, so
        ;; that a typespec canmention the enum by name.
        ;;
        ;; Note that when we generate this form, enumerators aren't known yet.
        ;; (We need to wait the form to be compiled to know that).
        ;; So the <c-enum-type> created with this form is provisional.  Later we'll
        ;; fill in enumerators.
        (define (make-cenum-type-expr cenum-form)
          (receive (name tag enumerators base-type-expr)
              (parse-cenum-form cenum-form)
            (quasirename r
              `(make-c-enum-type ',tag
                                 ,(if base-type-expr
                                    (quasirename r
                                      `(%resolve-typespec ,base-type-expr))
                                    (quasirename r
                                      `(default-c-enum-base-type)))
                                 '()))))

        ;; For each define-c-enum form, build a runtime
        ;; (make <foreign-c-enum> ...) expression.
        (define (make-cenum-expr cenum-form)
          (receive (name tag enumerators base-type-expr)
              (parse-cenum-form cenum-form)
            (quasirename r
              `(make <foreign-c-enum>
                 :scheme-name ',name
                 :tag ',tag
                 :enumerators ',enumerators
                 ;; The <c-enum-type> made by make-cenum-type-expr above; NAME
                 ;; is already bound to it here.  It goes through
                 ;; %resolve-typespec because a precompiled reference to a
                 ;; type binding arrives wrapped in a proxy type.
                 :type (%resolve-typespec ,name)))))

        ;; Body forms with synthesized callback body definitions prepended.
        ;; The body lambdas need to be visible by the time the FFI binding
        ;; for <name> is invoked, but they don't need to precede the C stub
        ;; load (the stub looks them up lazily via SCM_BIND_PROC).
        (define final-forms (reverse ccb-defines extra-forms))

        ;; NB: with-*-ffi should expand into definitions, so that
        ;; defined C functions (and other definitions) are visible
        ;; from the following expressions.  Be careful not to wrap
        ;; the expansion with let etc.
        (ecase subsystem
          [(:native)
           (quasirename r
             `(with-native-ffi ,dlo-var ,dlo-expr ,opts ,cdef-specs
                               ,final-forms))]
          [(:stub :stubgen)
           (when (eq? subsystem :stubgen)
             (warn "FFI :stubgen subsystem is now called :stub subsystem.\n"))
           (quasirename r
             `(with-stub-ffi ,dlo-var ,dlo-expr ,opts ,cdef-specs
                             ,final-forms))]
          [(:aot)
           (quasirename r
             `(with-aot-ffi ,dlo-var ,dlo-expr ,opts ,cdef-specs
                            ,final-forms))]
          )]))))

;;;
;;; Runtime support for the subsystems that generate a C stub
;;;

;; The :stub and :aot subsystems both drive the ffisetup procedure that
;; gauche.ffi.stubgen generates.  These two helpers live here, rather than
;; alongside the generator, so that the runtime path doesn't have to pull in
;; the code-generation machinery.
;;
;; Compute the extra arguments the generated ffisetup takes, from the cdef
;; instances.  Returns four values:
;;
;; pointer-ret-types   : return types of the pointer-returning functions, in
;;                       order, followed by the types of the pointer-typed
;;                       and aggregate-typed variables, in order; ffisetup
;;                       stores them in the static type variables used when
;;                       boxing the values or making the handles.
;; variadic-type-infos : (fixed-arg-types . ret-type) per variadic function,
;;                       in order; these populate the sub-stub type variables
;;                       %generate-float-substub needs at call time.
;; callback-infos      : one entry per <foreign-c-callback>, in order, of
;;                         (function-type ret-pointee-or-#f arg-pointee-or-#f ...)
;;                       function-type is the <c-function-type> instance used to
;;                       bind <name> as a native handle; the pointee entries
;;                       are the c-pointer types needed to box raw C pointers,
;;                       or #f for a non-pointer (the slot is consumed either
;;                       way, to keep the order parallel).
;; fn-tag-infos        : procedure tags of each <foreign-c-function>, in
;;                       order; ffisetup attaches them to the subrs it makes.
;;                       They are passed in rather than baked into the C code
;;                       so that they can mention runtime values---notably
;;                       the dlobj path, which the :aot subsystem doesn't
;;                       know when the C code is generated.
(define (ffi-setup-arguments cdef-instances)
  (values
   (append
    (filter-map (^[cdef] (and (is-a? cdef <foreign-c-function>)
                              (c-pointer-like-type? (~ cdef'return-type))
                              (~ cdef'return-type)))
                cdef-instances)
    (filter-map (^[cdef] (and (is-a? cdef <foreign-c-variable>)
                              (%cvar-needs-type? cdef)
                              (~ cdef'type)))
                cdef-instances))
   (filter-map (^[cdef] (and (is-a? cdef <foreign-c-function>)
                             (~ cdef'variadic?)
                             (cons (~ cdef'arg-types)
                                   (~ cdef'return-type))))
               cdef-instances)
   (filter-map
    (^[cdef]
      (and (is-a? cdef <foreign-c-callback>)
           (let ([atypes (~ cdef'arg-types)]
                 [rtype  (~ cdef'return-type)])
             `(,(make-c-function-type rtype atypes)
               ,(and (c-pointer-like-type? rtype) rtype)
               ,@(map (^t (and (c-pointer-like-type? t) t)) atypes)))))
    cdef-instances)
   (map (^[cdef] (~ cdef'tag-info))
        (filter (cut is-a? <> <foreign-c-function>) cdef-instances))))

;; ffisetup returns the reified enumerator lists, one per <foreign-c-enum> in
;; declaration order.  Fill each into the <c-enum-type> the enum-set name is
;; already bound to---the same object the generated code was built against.
(define (ffi-complete-enums! cdef-instances enumerator-lists)
  (for-each (^[cen enumerators]
              (c-enum-type-complete! (~ cen'type) enumerators
                                     (~ cen'scheme-name)))
            (filter (cut is-a? <> <foreign-c-enum>) cdef-instances)
            enumerator-lists))
