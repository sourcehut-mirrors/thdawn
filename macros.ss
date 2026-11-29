;; Copyright (C) 2026-present Vincent Lee; GPL-3.0-or-later
(library (macros)
  (export define-enum -> ->> some-> some->> thunk dotimes if-let when-let)
  (import (chezscheme))

  ;; threading macros from clojure
  (define-syntax ->
	(syntax-rules ()
	  [(_ x) x]
	  [(_ x (f fargs ...) rst ...)
	   (-> (f x fargs ...) rst ...)]
	  [(_ x f rst ...)
	   (-> (f x) rst ...)]))

  (define-syntax ->>
	(syntax-rules ()
	  [(_ x) x]
	  [(_ x (f fargs ...) rst ...)
	   (->> (f fargs ... x) rst ...)]
	  [(_ x f rst ...)
	   (->> (f x) rst ...)]))

  (define-syntax some->
	(syntax-rules ()
	  [(_ x) x]
	  [(_ x (f fargs ...) rst ...)
	   (let ([res (f x fargs ...)])
		 (and res
			  (some-> res rst ...)))]
	  [(_ x f rst ...)
	   (let ([res (f x)])
		 (and res
			  (some-> res rst ...)))]))

  (define-syntax some->>
	(syntax-rules ()
	  [(_ x) x]
	  [(_ x (f fargs ...) rst ...)
	   (let ([res (f fargs ... x)])
		 (and res
			  (some->> res rst ...)))]
	  [(_ x f rst ...)
	   (some->> (f x) rst ...)]))

  (define-syntax thunk
	(syntax-rules ()
	  [(_ e1 e2 ...)
	   (lambda () e1 e2 ...)]))

  (define-syntax dotimes
	(syntax-rules ()
	  [(_ times e1 e2 ...)
	   (do [(i 0 (fx1+ i))]
		   [(fx= i times)]
		 e1 e2 ...)]))

  (define-syntax when-let
	(syntax-rules ()
	  [(_ ([var expr]) b1 b2 ...)
	   (let ([var expr])
		 (when var
		   b1 b2 ...))]))

  (define-syntax if-let
	(syntax-rules ()
	  [(_ ([var expr]) then els)
	   (let ([var expr])
		 (if var then els))]))
  

  ;; reduces to define-enumeration but also generates a typed `enumname-case` macro that
  ;; ensures that all the case clauses are members of the enum because define-enumeration
  ;; does not expose the enum members externally, we need a wrapper that saves our own
  ;; copy of the enum members also generates a `enumname-complete-case` macro that ensures
  ;; all universe members are covered
  (define-syntax (define-enum x)
	(syntax-case x ()
      [(_ type-name (symbol ...) constructor-syntax)
       (and (identifier? #'type-name)
			(for-all identifier? #'(symbol ...))
			(identifier? #'constructor-syntax))
	   (with-syntax ([type-name-case
					  (datum->syntax
					   #'type-name (string->symbol
									(string-append
									 (symbol->string (syntax->datum #'type-name))
									 "-case")))]
					 [type-name-complete-case
					  (datum->syntax
					   #'type-name (string->symbol
									(string-append
									 (symbol->string (syntax->datum #'type-name))
									 "-complete-case")))])
		 #'(begin
			 (define-enumeration type-name (symbol ...) constructor-syntax)
			 (module ((type-name-case expand-time-this-enum)
					  (type-name-complete-case expand-time-this-enum))
			   (define-syntax expand-time-this-enum
				 (make-compile-time-value
				  (make-enumeration '(symbol ...))))
			   (define-syntax (type-name-case x)
				 (lambda (lookup)
				   (let ([expand-time-this-enum (lookup #'expand-time-this-enum)])
					 (syntax-case x ()
					   [(_ e clause1 clause2 (... ...))
						(begin
						  (for-each
						   (lambda (clause)
							 (define antecedent (car (syntax->list clause)))
							 (unless (or
									  (and (identifier? antecedent)
										   (free-identifier=? antecedent #'else))
									  (andmap (lambda (sym)
												(and (symbol? sym)
													 (enum-set-member?
													  sym expand-time-this-enum)))
											  (syntax->datum antecedent)))
							   (syntax-error antecedent "Clause antecedent contains non-symbol, or symbol not within the universe:")))
						   #'(clause1 clause2 (... ...)))
						  #'(case e clause1 clause2 (... ...)))]))))
			   (define-syntax (type-name-complete-case x)
				 (lambda (lookup)
				   (let* ([expand-time-this-enum (lookup #'expand-time-this-enum)]
						  ;; returns missing enumerators as a list
						  [missing-enumerators
						   (lambda (clauses)
							 (define ctor (enum-set-constructor expand-time-this-enum))
							 (let loop ([seen (ctor '())]
										[cur clauses])
							   (if (null? cur)
								   (enum-set->list
									(enum-set-difference expand-time-this-enum seen))
								   (loop (let* ([antecedent (car (syntax->list (car cur)))])
										   (if (and
												(identifier? antecedent)
												(free-identifier=? antecedent #'else))
											   seen
											   ;; TODO error check that the antecedent
											   ;; members are all symbols, like we do
											   ;; for incomplete case
											   ;; currently it'll just bomb in set union
											   ;; Also we should probably check dupes?
											   (enum-set-union
												seen
												(ctor (syntax->datum antecedent)))))
										 (cdr cur)))))])
					 (syntax-case x ()
					   [(_ e clause1 clause2 (... ...))
						(begin
						  (let ([missing (missing-enumerators
										  #'(clause1 clause2 (... ...)))])
							(unless (null? missing)
							  (syntax-error
							   #'(clause1 clause2 (... ...))
							   (format "Enum values ~a not covered by case"
									   (map symbol->string missing)))))
						  #'(case e clause1 clause2 (... ...)))])))))))]))
  )
  
