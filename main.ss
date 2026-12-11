;; Copyright (C) 2025 Vincent Lee; GPL-3.0-or-later
;; this is needed separately to bring add-prefix into scope when treating this
;; file as a r6rs Program
(import (chezscheme))
(import (add-prefix (raylib) raylib:)
		(coro) (geom) (funcutils) (config) (sort) (platform) (macros))
(alias λ lambda)
(alias vnth vector-ref)
(alias vlen vector-length)
(alias fx2fl fixnum->flonum)
(alias roll pseudo-random-generator-next!) ;; convenience alias
(define (vrand v rng)
  (vnth v (roll rng (vlen v))))
(define (vnth-mod v n)
  (vnth v (fxmod n (vlen v))))

;; for dev only, makes a function lazily looked up at runtime so
;; you can hot-reload its body. Mostly useful for the gui methods.
(define-syntax lazify
  (syntax-rules ()
	[(_ f)
	 (lambda _args (apply f _args))]))
(define-syntax namedλ
  (syntax-rules ()
	[(_ name rest ...)
	 (let ([name (lambda rest ...)])
	   name)]))
(define (game-version)
  (define-syntax (game-version-impl stx)
	(syntax-case stx ()
	  [id (identifier? #'id)
	  (let ([ver (getenv "BUILD_VERSION")])
		(datum->syntax #'id (or ver "v0.0")))]))
  game-version-impl)
(define is-dev (string=? "v0.0" (game-version)))
(define-enumeration vkey
  (up down left right shoot bomb focus pause
	  screenshot quick-restart quick-quit skip-dialogue)
  vkeys)
(define empty-vkeys (vkeys))
(define vkeys-proc (enum-set-constructor empty-vkeys))
(define-enum window-mode
  (w640x480 w960x720 w1280x960 w1440x1080 borderless)
  wmodes)
(define (window-mode-name w)
  (window-mode-complete-case w
	[(w640x480) "Windowed 640x480"]
	[(w960x720) "Windowed 960x720"]
	[(w1280x960) "Windowed 1280x960"]
	[(w1440x1080) "Windowed 1440x1080"]
	[(borderless) "Borderless Fullscreen"]))
(define-enum scaling-mode
  (nearest linear)
  scaling-modes)
(define (scaling-mode-name m)
  (scaling-mode-complete-case m
	[(nearest) "Nearest Neighbor"]
	[(linear) "Linear Interpolation"]))
(define draw-bounds
  (let ([calculate-fullscreen-renderbounds
		 (thunk
		  ;; assumes we are already in borderless fullscreen
		  (define-values (w0 h) (raylib:get-window-size))
		  (define w (inexact (* 4/3 h)))
		  ;; there's probably some off by ones here but whatever
		  ;; no one has monitors with odd pixel dimensions, right?
		  (define margin (inexact (/ (- w0 w) 2)))
		  (make-rectangle margin 0.0 w (fx2fl h)))]
		[w640 (make-rectangle 0.0 0.0 640.0 480.0)]
		[w960 (make-rectangle 0.0 0.0 960.0 720.0)]
		[w1280 (make-rectangle 0.0 0.0 1280.0 960.0)]
		[w1440 (make-rectangle 0.0 0.0 1440.0 1080.0)])
	(λ (w)
	  (window-mode-complete-case w
		[(w640x480) w640]
		[(w960x720) w960]
		[(w1280x960) w1280]
		[(w1440x1080) w1440]
		[(borderless) (calculate-fullscreen-renderbounds)]))))
(define doremi-color #xff69fcff) ;; or #xff7fbcff ?
(define aiko-color #x00ffffff)
(define hazuki-color #xffa500ff)
(define group-color #xffd700ff)

(include "keyconsts.ss")
(define (key-name k)
  ;; names which we want to override (Numpad ones, for disambiguation)
  ;; or for which get-key-name returns no name
  ;; copypasta from raylib.h KeyboardKey
  (define overrides
	'((32 . "Space") (256 . "Escape") (257 . "Enter")
	  (258 . "Tab") (259 . "Backspace") (260 . "Insert")
	  (261 . "Delete") (262 . "Right") (263 . "Left")
	  (264 . "Down") (265 . "Up") (266 . "PageUp")
	  (267 . "PageDown") (268 . "Home") (269 . "End")
	  (280 . "CapsLock") (281 . "ScrollLock") (282 . "NumLock")
	  (283 . "PrintScreen") (284 . "PauseBrk")
	  (290 . "F1") (291 . "F2") (292 . "F3") (293 . "F4")
	  (294 . "F5") (295 . "F6") (296 . "F7") (297 . "F8")
	  (298 . "F9") (299 . "F10") (300 . "F11") (301 . "F12")
	  (340 . "LShift") (341 . "LControl") (342 . "LAlt") (343 . "LSuper")
	  (344 . "RShift") (345 . "RControl") (346 . "RAlt") (347 . "RSuper")
	  (348 . "Menu")
	  (320 . "NumPad0") (321 . "NumPad1") (322 . "NumPad2")
	  (323 . "NumPad3") (324 . "NumPad4") (325 . "NumPad5")
	  (326 . "NumPad6") (327 . "NumPad7") (328 . "NumPad8")
	  (329 . "NumPad9") (330 . "NumPadDot") (331 . "NumPad/")
	  (332 . "NumPad*") (333 . "NumPad-") (334 . "NumPad+")
	  (335 . "NumPadEnter") (336 . "NumPadEqual")))
  (or (let ([p (assq k overrides)])
		(and p (cdr p)))
	  (raylib:get-key-name k)
	  (string-append "Unknown Key " (number->string k))))

(define-enum miscenttype
  ;; NB: ordered by their draw order, from first to last
  (mainshot needle small-piv point big-piv
			bomb-frag life-frag bomb life steak)
  make-miscent-type-set)
(define miscent-render-order (enum-set->list
							  (enum-set-universe (make-miscent-type-set))))
(define-enum particletype
  (cancel itemvalue enmdeath graze spellbonus maple-grayscale maple
		  circle-hint-opaque
		  circle-hint clear-bonus
		  warning-line
		  text-hint doremi-title hazuki-title aiko-title
		  stage-title stage-blurb)
  make-particletype-set)

(define-enumeration miscentflag
  (autocollect)
  miscentflags)
(define empty-miscentflags (miscentflags))

(define (round-score to-add) ;; to-add can be a flonum
  (define rounded (eround to-add))
  (define rem (remainder rounded 10))
  (define res (* 10 (quotient rounded 10)))
  (if (>= rem 5)
	  (+ 10 res)
	  res))

(define config #f)
(define (cheats-on?)
  (assqdr 'cheats config))

(define-syntax interval-loop
  (syntax-rules ()
	[(_ intvl b ...)
	 (let loop ()
	   b ...
	   (wait intvl)
	   (loop))]))
(define-syntax interval-loop-while
  (syntax-rules ()
	[(_ intvl cond b ...)
	 (let loop ()
	   (when cond
		 b ...
		 (wait intvl)
		 (loop)))]))
(define-syntax interval-loop-until
  (syntax-rules ()
	[(_ intvl cond b ...)
	 (let loop ()
	   (unless cond
		 b ...
		 (wait intvl)
		 (loop)))]))
(define-syntax loop-forever
  (syntax-rules ()
	[(_ b ...)
	 (interval-loop 1 b ...)]))
(define-syntax loop-until
  (syntax-rules ()
	[(_ condition b ...)
	 (let loop ()
	   (unless condition
		 b ...
		 (yield)
		 (loop)))]))
(define-syntax loop-while
  (syntax-rules ()
	[(_ condition b ...)
	 (let loop ()
	   (when condition
		 b ...
		 (yield)
		 (loop)))]))

(include "assets.ss")

(define-record-type sprite-descriptor
  (fields
   tx-accessor
   ;; if present, then tx-accessor must point to an atlas, and the subid
   ;; is further used to index into the atlas' locations map to get a base offset
   subid
   bounds
   center-shift)
  (sealed #t))

(define basic-colors '(red magenta blue cyan green yellow orange white))
(define basic-colors-str (map symbol->string basic-colors))
(define sprite-data
  (let ()
  (define ret (make-hashtable symbol-hash eq?))
  (define shift8 (vec2 -8.0 -8.0))
  (define shift16 (vec2 -16.0 -16.0))
  (define shift24 (vec2 -24.0 -24.0))
  (define shift32 (vec2 -32.0 -32.0))
  (define make
	(case-lambda
	  [(type accessor x y width height shift)
	   (make type accessor #f x y width height shift)]
	  [(type accessor subid x y width height shift)
	   (symbol-hashtable-set!
		ret type
		(make-sprite-descriptor accessor subid
								(fxvector x y width height)
								shift))]))
  (define make-vertical-group
	(case-lambda
	  [(prefix elems accessor x y width height shift)
	   (make-vertical-group prefix elems accessor #f x y width height shift)]
	  [(prefix elems accessor subid x y width height shift)
	   (for-each-indexed
		(λ (i elem)
		  (define type
			(string->symbol (string-append
							 (symbol->string prefix)
							 "-"
							 (symbol->string elem))))
		  (make type accessor subid x (+ y (* i height)) width height shift))
		elems)]))
  ;; skip double the space between each member of the group
  (define make-vertical-group-skip
	(case-lambda
	  [(prefix elems accessor x y width height shift)
	   (make-vertical-group-skip prefix elems accessor #f x y width height shift)]
	  [(prefix elems accessor subid x y width height shift)
	   (for-each-indexed
		(λ (i elem)
		  (define type
			(string->symbol (string-append
							 (symbol->string prefix)
							 "-"
							 (symbol->string elem))))
		  (make type accessor subid x (+ y (* 2 i height)) width height shift))
		elems)]))
  ;; lasers
  (for-each-indexed
   (λ (i color)
	 (define type
	   (string->symbol (string-append "fixed-laser-" color)))
	 (make type txbundle-laser4 0 (+ (* 2 i 16) 3) 256 10 v2zero))
   basic-colors-str)
  ;; bullets
  (make-vertical-group-skip
   'pellet basic-colors
   txbundle-bullet-atlas 'bullet2 176 0 16 16 shift8)
  (make-vertical-group-skip
   'rice basic-colors
   txbundle-bullet-atlas 'bullet2 160 0 16 16 shift8)
  (make-vertical-group-skip
   'small-star basic-colors
   txbundle-bullet-atlas 'bullet2 96 0 16 16 shift8)
  (make-vertical-group
   'big-star basic-colors
   txbundle-bullet-atlas 'bullet2 224 0 32 32 shift16)
  (make-vertical-group
   'preimg basic-colors
   txbundle-bullet-atlas 'bullet1 80 0 32 32 shift16)
  (make-vertical-group
   'butterfly basic-colors
   txbundle-bullet-atlas 'bullet1 112 0 32 32 shift16)
  (make-vertical-group
   'ellipse basic-colors
   txbundle-bullet-atlas 'bullet1 224 0 32 32 shift16)
  (make-vertical-group-skip
   'arrowhead basic-colors
   txbundle-bullet-atlas 'bullet1 0 0 16 16 shift8)
  (make-vertical-group-skip
   'amulet basic-colors
   txbundle-bullet-atlas 'bullet1 152 0 16 16 shift8)
  (make-vertical-group
   'glow-ball basic-colors
   txbundle-bullet-atlas 'bullet4 64 0 32 32 shift16)
  (make-vertical-group
   'small-ball basic-colors
   txbundle-bullet-atlas 'bullet1 176 0 32 32 shift16)
  (make-vertical-group
   'medium-ball basic-colors
   txbundle-bullet-atlas 'bullet2 192 0 32 32 shift16)
  (make-vertical-group
   'ice-shard basic-colors
   txbundle-bullet-atlas 'bullet2 128 0 16 16 shift8)
  (make-vertical-group
   'knife basic-colors
   txbundle-bullet-atlas 'bullet3 0 0 32 32 (vec2 -15.0 -16.0))
  (make-vertical-group-skip
   'bacteria basic-colors
   txbundle-bullet-atlas 'bullet3 48 0 16 16 shift8)
  (make-vertical-group-skip
   'kunai basic-colors
   txbundle-bullet-atlas 'bullet3 80 0 16 16 shift8)
  (make-vertical-group
   'droplet basic-colors
   txbundle-bullet-atlas 'bullet3 112 0 16 16 shift8)
  (make-vertical-group
   'heart basic-colors
   txbundle-bullet-atlas 'bullet4 128 0 32 32 shift16)
  (make-vertical-group
   'border-ball basic-colors
   txbundle-bullet-atlas 'bullet4 224 0 32 32 shift16)
  (make-vertical-group
   'arrow basic-colors
   txbundle-bullet-atlas 'bullet4 96 0 32 32 (vec2 -24.0 -16.0)) ;; also too big
  (make-vertical-group
   'rest basic-colors
   txbundle-bullet-atlas 'bullet6 192 0 32 32 shift16)

  (make 'glow-orb-red txbundle-bullet-atlas 'bullet5 0 0 64 64 shift32)
  (make 'glow-orb-green txbundle-bullet-atlas 'bullet5 0 64 64 64 shift32)
  (make 'glow-orb-magenta txbundle-bullet-atlas 'bullet5 64 0 64 64 shift32)
  (make 'glow-orb-yellow txbundle-bullet-atlas 'bullet5 64 64 64 64 shift32)
  (make 'glow-orb-blue txbundle-bullet-atlas 'bullet5 0 128 0 64 shift32)
  (make 'glow-orb-orange txbundle-bullet-atlas 'bullet5 128 64 64 64 shift32)
  (make 'glow-orb-cyan txbundle-bullet-atlas 'bullet5 192 0 64 64 shift32)
  (make 'glow-orb-white txbundle-bullet-atlas 'bullet5 192 64 64 64 shift32)

  (make 'bubble-red txbundle-bullet-atlas 'bullet-ball-huge 0 0 64 64 shift32)
  (make 'bubble-green txbundle-bullet-atlas 'bullet-ball-huge 0 64 64 64 shift32)
  (make 'bubble-magenta txbundle-bullet-atlas 'bullet-ball-huge 64 0 64 64 shift32)
  (make 'bubble-yellow txbundle-bullet-atlas 'bullet-ball-huge 64 64 64 64 shift32)
  (make 'bubble-blue txbundle-bullet-atlas 'bullet-ball-huge 128 0 64 64 shift32)
  (make 'bubble-orange txbundle-bullet-atlas 'bullet-ball-huge 128 64 64 64 shift32)
  (make 'bubble-cyan txbundle-bullet-atlas 'bullet-ball-huge 192 0 64 64 shift32)
  (make 'bubble-white txbundle-bullet-atlas 'bullet-ball-huge 192 64 64 64 shift32)

  (for-each-indexed
   (λ (i color)
	 (define shift (vec2 -30.0 -16.0))
	 (do [(j 0 (add1 j))]
		 [(> j 2)]
	   (make (string->symbol (string-append "music-" color (number->string j)))
		 txbundle-bullet-atlas 'bullet-music (* 60 i) (* 32 j) 60 32 shift)))
   basic-colors-str)

  (for-each-indexed
   (λ (i color)
	 (define shift (vec2 -24.0 -16.0))
	 (do [(j 0 (add1 j))]
		 [(= j 4)]
	   (make (string->symbol
			  (string-append "fireball-" color (number->string j)))
		 txbundle-bullet-atlas 'bullet-fireball (* 48 i) (* 32 j) 48 32 shift)))
   basic-colors-str)

  ;; small fairies
  (do [(i 0 (add1 i))]
	  [(>= i 12)]
	;; this is gross but not sure what names would be less bad than
	;; just straight up integers. See rendering code for what each one means.
	(let* ([snum (number->string i)]
		   [red (->> snum
					 (string-append "red-fairy")
					 string->symbol)]
		   [green (->> snum
					   (string-append "green-fairy")
					   string->symbol)]
		   [blue (->> snum
					  (string-append "blue-fairy")
					  string->symbol)]
		   [yellow (->> snum
						(string-append "yellow-fairy")
						string->symbol)])
	  (make red txbundle-enemy1 (* 32 i) 384 32 32 shift16)
	  (make green txbundle-enemy1 (* 32 i) 416 32 32 shift16)
	  (make blue txbundle-enemy1 (* 32 i) 448 32 32 shift16)
	  (make yellow txbundle-enemy1 (* 32 i) 480 32 32 shift16)))

  (for-each
   (λ (p)
	 (define type (car p))
	 (define y (cdr p))
	 (do [(i 0 (add1 i))]
		 [(= i 8)]
	   (let-values ([(name) (->> (number->string i)
								 (string-append type)
								 string->symbol)]
					[(row col) (div-and-mod i 4)])
		 (make name txbundle-wisp
			   (* i 32) y
			   32 32 shift16))))
   '(("red-wisp" . 0)
	 ("green-wisp" . 32)
	 ("blue-wisp" . 64)
	 ("yellow-wisp" . 96)))

  (for-each
   (λ (l)
	 (define type (car l))
	 (define start-x (cadr l))
	 (define start-y (caddr l))
	 (do [(i 0 (add1 i))]
		 [(>= i 12)]
	   ;; likewise gross
	   (let-values ([(name) (->> (number->string i)
								 (string-append type)
								 string->symbol)]
					[(row col) (div-and-mod i 4)])
		 (make name txbundle-enemy1
			   (+ start-x (* 48 col))
			   (+ start-y (* 48 row))
			   48 48 shift24))))
   '(("medium-red-fairy" 320 0)
	 ("medium-blue-fairy" 320 144)))

  (do [(i 0 (add1 i))]
	  [(>= i 12)]
	;; likewise gross
	(let-values ([(name) (->> (number->string i)
							  (string-append "big-fairy")
							  string->symbol)]
				 [(row col) (div-and-mod i 4)])
	  (make name txbundle-enemy1
			(* 64 col)
			(+ 192 (* 64 row))
			64 64 shift32)))

  ;; these are the bullets, the ones below are the enemies.
  ;; Hopefully not too confusing.
  (make 'yinyang-red txbundle-enemy1 192 0 32 32 shift16)
  (make 'yinyang-green txbundle-enemy1 224 0 32 32 shift16)
  (make 'yinyang-blue txbundle-enemy1 256 0 32 32 shift16)
  (make 'yinyang-magenta txbundle-enemy1 288 0 32 32 shift16)

  (make 'red-yinyang txbundle-enemy1 192 64 32 32 shift16)
  (make 'green-yinyang txbundle-enemy1 224 64 32 32 shift16)
  (make 'blue-yinyang txbundle-enemy1 256 64 32 32 shift16)
  (make 'magenta-yinyang txbundle-enemy1 288 64 32 32 shift16)
  (make 'red-yinyang-outer txbundle-enemy1 192 96 32 32 shift16)
  (make 'green-yinyang-outer txbundle-enemy1 224 96 32 32 shift16)
  (make 'blue-yinyang-outer txbundle-enemy1 256 96 32 32 shift16)
  (make 'magenta-yinyang-outer txbundle-enemy1 288 96 32 32 shift16)
  (make 'aura-red txbundle-enemy1 192 32 32 32 shift16)
  (make 'aura-green txbundle-enemy1 224 32 32 32 shift16)
  (make 'aura-blue txbundle-enemy1 256 32 32 32 shift16)
  (make 'aura-magenta txbundle-enemy1 288 32 32 32 shift16)

  ;; items
  (make 'life-frag txbundle-item 0 32 32 32 shift16)
  (make 'big-piv txbundle-item 0 64 32 32 shift16)
  (make 'life txbundle-item 0 96 32 32 shift16)
  (make 'bomb-frag txbundle-item 0 128 32 32 shift16)
  (make 'steak txbundle-item 128 0 32 32 shift16)
  (make 'point txbundle-item 32 0 32 32 shift16)
  (make 'small-piv txbundle-item 32 96 32 32 shift16)
  (make 'bomb txbundle-item 32 128 32 32 shift16)

  ;; misc
  (make 'focus-sigil txbundle-misc 128 0 64 64 (vec2 -32.0 -32.0))
  (make 'mainshot txbundle-reimu 192 160 64 16 (vec2 -54.0 -8.0))
  (make 'option txbundle-reimu 64 144 16 16 shift8)
  (make 'needle txbundle-reimu 64 176 64 16 (vec2 -54.0 -8.0))
  (make 'life-third txbundle-hint 288 16 16 16 v2zero)
  (make 'life-two-thirds txbundle-hint 320 16 16 16 v2zero)
  (make 'life-full txbundle-hint 304 0 16 16 v2zero)
  (make 'bomb-third txbundle-hint 288 32 16 16 v2zero)
  (make 'bomb-two-thirds txbundle-hint 320 32 16 16 v2zero)
  (make 'bomb-full txbundle-hint 336 0 16 16 v2zero)
  (make 'magicircle txbundle-magicircle 0 0 256 256 (vec2 -128.0 -128.0))
  (make 'enemy-indicator txbundle-misc 128 72 48 16 (vec2 -24.0 0.0))
  (make 'maple-grayscale txbundle-misc 0 0 32 32 shift16)
  (make 'maple txbundle-misc 0 32 32 32 shift16)
  (make 'flower-red txbundle-bosstitle-flowers 0 0 32 32 shift16)
  (make 'flower-orange txbundle-bosstitle-flowers 0 32 32 32 shift16)
  (make 'flower-blue txbundle-bosstitle-flowers 0 64 32 32 shift16)
  (make 'boss-doremi txbundle-sprite-doremi 0 0 64 96 (vec2 -32.0 -48.0))
  (make 'boss-hazuki txbundle-sprite-hazuki 0 0 64 96 (vec2 -32.0 -48.0))
  (make 'boss-aiko txbundle-sprite-aiko 0 0 64 96 (vec2 -32.0 -48.0))
  ret))

(define (sprite-texture-and-bounds textures data)
  (define atlas-or-texture ((sprite-descriptor-tx-accessor data) textures))
  (define bounds (sprite-descriptor-bounds data))
  (if (atlas? atlas-or-texture)
	  (let ([offset (symbol-hashtable-ref
					 (atlas-locations atlas-or-texture)
					 (sprite-descriptor-subid data) #f)])
		(values (atlas-texture atlas-or-texture)
				(fx+ (car offset) (fxvector-ref bounds 0))
				(fx+ (cdr offset) (fxvector-ref bounds 1))
				(fxvector-ref bounds 2)
				(fxvector-ref bounds 3)))
	  (values atlas-or-texture
			  (fxvector-ref bounds 0)
			  (fxvector-ref bounds 1)
			  (fxvector-ref bounds 2)
			  (fxvector-ref bounds 3))))

(define current-stage-ctx #f)

(define-syntax (define-stage-accessor stx)
  (syntax-case stx ()
	[(k field)
	 (with-syntax ([field-accessor
					(datum->syntax #'k (string->symbol
										(string-append "stage-ctx-"
													   (symbol->string
														(syntax->datum #'field)))))]
				   [field-mutator
					(datum->syntax #'k (string->symbol
										(string-append "stage-ctx-"
													   (symbol->string
														(syntax->datum #'field))
													   "-set!")))])
	   #'(define-syntax field
		   (identifier-syntax
			[field (field-accessor current-stage-ctx)]
			[(set! field e) (field-mutator current-stage-ctx e)])))]))
(define-syntax define-stage-accessors
  (syntax-rules ()
	[(_ f)
	 (define-stage-accessor f)]
	[(_ f g rest ...)
	 (begin
	   (define-stage-accessor f)
	   (define-stage-accessors g rest ...))]))
(define-stage-accessors
  live-bullets live-enm live-misc-ents
  frames iframes respawning start-shot-frames
  bombing death-timer graze player-x player-y item-value current-score
  life-stock bomb-stock game-rng last-player-movement-dir
  bomb-sweep-x-left bomb-sweep-x-right bomb-sweep-y-up bomb-sweep-y-down
  initial-bomb-sweep-x-left initial-bomb-sweep-x-right
  initial-bomb-sweep-y-up initial-bomb-sweep-y-down
  player-dx-render focus-frames focused-immediate option-xs option-ys screenshake)
(define (is-replay)
  (fxnonnegative? (stage-ctx-replay-idx current-stage-ctx)))
(define (is-liveplay)
  (not (is-replay)))
(include "enm.ss")
(include "bullet.ss")

(define (draw-laser-sprite textures sprite-id x y length radius
						   rotation shine-sprite)
  (define data (symbol-hashtable-ref sprite-data sprite-id #f))
  (define-values (texture u v w h) (sprite-texture-and-bounds textures data))
  (raylib:with-matrix
   (raylib:translatef x y 0.0)
   (raylib:rotatef (todeg rotation) 0.0 0.0 1.0)
   ;; rotate about the left edge, halfway down
   (raylib:translatef 0.0 (fl- radius) 0.0)
   (raylib:draw-texture-pro-fix
	texture u v w h
	(make-rectangle 0.0 0.0 length (fl* radius 2.0))
	v2zero 0.0 -1))
  (when shine-sprite
	(draw-sprite-with-rotation
	 textures shine-sprite
	 (fx2fl (fxmod (fx* frames 11) 360))
	 x y -1)))

(define (draw-sprite textures sprite-id x y color)
  (define data (symbol-hashtable-ref sprite-data sprite-id #f))
  (define-values (texture u v w h) (sprite-texture-and-bounds textures data))
  (define cshift (sprite-descriptor-center-shift data))
  (raylib:draw-texture-rec-fix
   texture u v w h
   (fl+ x (v2x cshift)) (fl+ y (v2y cshift))
   color))

(define (draw-sprite-mirror-x textures sprite-id x y color)
  (define data (symbol-hashtable-ref sprite-data sprite-id #f))
  (define-values (texture u v w h) (sprite-texture-and-bounds textures data))
  (define cshift (sprite-descriptor-center-shift data))
  (raylib:draw-texture-rec-fix
   texture
   u v (fx- w) h
   (fl+ x (v2x cshift)) (fl+ y (v2y cshift))
   color))

(define (draw-sprite-pro textures sprite-id dest color)
  (define data (symbol-hashtable-ref sprite-data sprite-id #f))
  (define-values (texture u v w h) (sprite-texture-and-bounds textures data))
  (raylib:draw-texture-pro-fix
   texture u v w h
   dest v2zero 0.0 color))

(define (draw-sprite-with-rotation textures sprite-id rotation x y color)
  (define data (symbol-hashtable-ref sprite-data sprite-id #f))
  (define-values (texture u v w h) (sprite-texture-and-bounds textures data))
  (define center-shift (sprite-descriptor-center-shift data))
  (raylib:with-matrix
   (raylib:translatef x y 0.0)
   (raylib:rotatef rotation 0.0 0.0 1.0)
   (raylib:translatef (v2x center-shift) (v2y center-shift) 0.0)
   (raylib:draw-texture-rec-fix texture u v w h 0.0 0.0 color)))

(define (draw-sprite-pro-with-rotation textures sprite-id rotation dest color)
  (define data (symbol-hashtable-ref sprite-data sprite-id #f))
  (define-values (texture u v w h) (sprite-texture-and-bounds textures data))
  (raylib:draw-texture-pro-fix
   texture u v w h dest
   (vec2 (/ (rectangle-width dest) 2.0) (/ (rectangle-height dest) 2.0))
   rotation color))

(define (draw-sprite-with-scale-rotation textures sprite-id rotation scale x y color)
  (define data (symbol-hashtable-ref sprite-data sprite-id #f))
  (define-values (texture u v w h) (sprite-texture-and-bounds textures data))
  (define center-shift (sprite-descriptor-center-shift data))
  (raylib:with-matrix
   (raylib:translatef x y 0.0)
   (raylib:rotatef (inexact rotation) 0.0 0.0 1.0)
   (raylib:scalef scale scale 1.0)
   (raylib:translatef (v2x center-shift) (v2y center-shift) 0.0)
   (raylib:draw-texture-rec-fix texture u v w h 0.0 0.0 color)))

(define (packcolor r g b a)
  (fxlogior (fxsll r 24) (fxsll g 16) (fxsll b 8) a))
(define (override-alpha color a)
  (fxlogior (fxlogand color (fxlognot #xff)) a))
(define red (packcolor 230 41 55 255))
(define green (packcolor 0 228 48 255))
(define invincible-flash (packcolor 64 64 255 255))
(define damage-flash (packcolor 255 64 64 255))
(define crit-damage-flash (packcolor 64 16 16 255))
(define selected-base-color #xc87affff)
(define (selected-color)
  (define t (fl+ 0.2 (fl* 0.2 (flsin (inexact (/ true-frames 12))))))
  (fxior (hsv->rgba 275.0
					(fl+ 0.4 t)
					1.0)
		 #xff))

;; [31-416] x bounds of playfield in the hud texture
;; [15-463] y bounds of playfield in the hud texture
;; idea is to have logical game x in [-192, 192] (192 is (416-31)/2, roughly), and y in [0, 448]
;; logical game 0, 0 is at gl (31+(416-31)/2), 15
;; offset logical coords by 223, 15 to get to GL coords for render
(define playfield-render-offset-x 223)
(define playfield-render-offset-y 15)
(define playfield-render-offset (vec2 (fx2fl playfield-render-offset-x)
										(fx2fl playfield-render-offset-y)))
(define playfield-min-x -192)
(define playfield-min-y 0)
(define playfield-max-x 192)
(define playfield-max-y 448)
(define playfield-min-render-x (+ playfield-min-x playfield-render-offset-x))
(define playfield-max-render-x (+ playfield-max-x playfield-render-offset-x))
(define playfield-min-render-y (+ playfield-min-y playfield-render-offset-y))
(define playfield-max-render-y (+ playfield-max-y playfield-render-offset-y))
(define playfield-width (- playfield-max-x playfield-min-x))
(define playfield-height (- playfield-max-y playfield-min-y))
(define playfield-hypot (flsqrt (fx2fl (+ (* playfield-width playfield-width)
										  (* playfield-height playfield-height)))))
(define poc-y 160)

(define (in-bounds x y)
  (and (fl<= (fx2fl playfield-min-x) x (fx2fl playfield-max-x))
	   (fl<= (fx2fl playfield-min-y) y (fx2fl playfield-max-y))))

(define (hit-x-impl x y ty facing)
  (define res
	(fl+ x (fl*
			(fl/ (flcos facing) (flsin facing))
			(fl- (fx2fl ty) y))))
  (and (<= playfield-min-x res playfield-max-x)
	   res))

(define (hit-top-x x y facing)
  (define rfacing (flmod facing tau))
  ;; facing bottom half of screen, cannot hit top
  (and (not (fl<= 0.0 rfacing pi))
	   (hit-x-impl x y playfield-min-y rfacing)))

(define (hit-bot-x x y facing)
  (define rfacing (flmod facing tau))
  ;; facing top of screen, cannot hit top
  (and (not (fl<= pi rfacing tau))
	   (hit-x-impl x y playfield-max-y rfacing)))

(define (hit-y-impl x y tx facing)
  (define res
	(fl+ y (fl* (fl/ (flsin facing) (flcos facing))
				(fl- (fx2fl tx) x))))
  (and (<= playfield-min-y res playfield-max-y)
	   res))

(define (hit-left-y x y facing)
  (define rfacing (flmod facing tau))
  ;; facing right side of screen, cannot hit left
  (and (not (or (fl<= 0.0 rfacing hpi)
				(fl<= (fl* 3.0 hpi) rfacing tau)))
	   (hit-y-impl x y playfield-min-x rfacing)))

(define (hit-right-y x y facing)
  (define rfacing (flmod facing tau))
  ;; facing left side of screen, cannot hit right
  (and (not (fl<= hpi rfacing (fl* 3.0 hpi)))
	   (hit-y-impl x y playfield-max-x rfacing)))

;; This is the general shape of replay records, except instead of a record
;; We'll store it as a plain vector to save space from having to serialize
;; the RTD over and over again.
#;(define-record-type replay-record
  (fields
   frame
   edge-pressed
   edge-released
   level-pressed
   rng-state
   ;; if non-#f, seconds that the game was paused between this frame and the previous one, preformatted as a string
   unpaused)
  (sealed #t))
(define (make-replay-record frame edge-pressed edge-released level-pressed)
  (vector frame edge-pressed edge-released level-pressed #f #f))
(define (save-rng-state reprecord)
  (vector-set! reprecord 4 (pseudo-random-generator->vector game-rng)))
(define (save-pause-duration reprecord seconds)
  (vector-set! reprecord 5 seconds))

;; Everything having to do with an active dialogue session
(define-record-type dialogue-ctx
  (fields
   id
   data ;; vector of dialogue data
   (mutable idx) ;; index into dialogue
   ;; (timestamp . sym) for timed messages.
   ;; sym can be:
   ;; - `pin` to forbid advancing until `frames` exceeds the timestamp
   ;; - `fullauto` forbid advancing and auto advance when the timestamp is reached
   ;; - `auto` allow advancing but auto advance when the timestamp is reached
   ;; set to (-1 . #f) when not specified.
   (mutable pin)
   ;; whether reimu has had a line in this dialogue at least once
   (mutable reimu-spoken)
   ;; last speaker on the enemy side, #f if no enemy has spoken yet
   (mutable last-enemy-speaker))
  (sealed #t))

(define-record-type stage-ctx
  (fields
   ;; list of accumulated records during a liveplay,
   ;; will only be reversed at the end when we write out the replay
   (mutable replay-output)
   ;; if playing a replay, the vector of replay records, otherwise #f
   replay-records
   ;; if playing a replay, the index into replay-records of the next
   ;; record pending processing, otherwise -1
   (mutable replay-idx)
   (mutable next-bullet-id)
   live-bullets
   ;; for render. Does not hold the bullet objects, merely indexes into live-bullets
   ;; this avoids having to copy all the bullets into this array before sorting
   sorted-bullets 
   live-enm
   live-misc-ents
   ;; Number of frames the current stage has been running.
   ;; Does not increment when paused
   (mutable frames)
   ;; Remaining frames of invincibility
   (mutable iframes)
   ;; Nonzero if going through the respawn animation
   (mutable respawning)
   ;; The value of frames when the shot button was pressed down.
   ;; -1 if shot is not currently held
   (mutable start-shot-frames)
   ;; Nonzero if a bomb is in progress
   (mutable bombing)
   ;; If positive, player is going to be killed in N frames, unless a bomb is used.
   (mutable death-timer)
   (mutable graze)
   (mutable player-x)
   (mutable player-y)
   (mutable item-value)
   (mutable current-score)
   ;; fragments are stored as Scheme's fractional data types
   (mutable life-stock)
   (mutable bomb-stock)
   game-rng
   (mutable bomb-sweep-x-left)
   (mutable bomb-sweep-x-right)
   (mutable bomb-sweep-y-up)
   (mutable bomb-sweep-y-down)
   (mutable initial-bomb-sweep-x-left)
   (mutable initial-bomb-sweep-x-right)
   (mutable initial-bomb-sweep-y-up)
   (mutable initial-bomb-sweep-y-down)
   ;; Increments away from 0 whenever horizontal movement happens, returns to 0 otherwise
   (mutable player-dx-render)
   ;; increases when focus is held, decreases when it isn't
   ;; used for things that smooth over several frames
   (mutable focus-frames)
   (mutable focused-immediate)
   option-xs
   option-ys
   ;; vec of any active dialogue, or #f if no dialogue active
   (mutable dialogue)
   ;; index into dialogue
   (mutable dialogue-idx)
   ;; (timestamp . sym) for timed messages.
   ;; sym can be:
   ;; - `pin` to forbid advancing until `frames` exceeds the timestamp
   ;; - `fullauto` forbid advancing and auto advance when the timestamp is reached
   ;; - `auto` allow advancing but auto advance when the timestamp is reached
   ;; set to (-1 . #f) when no dialogue active.
   (mutable dialogue-pin)
   ;; unit vector of the direction the player moved in the last frame, zero vector
   ;; if no movement
   (mutable last-player-movement-dir)
   ;; Set when a pause gui is opened. when non-#f, the next frame after unpausing, the
   ;; time difference from this timestamp to the current time is computed and saved in the
   ;; replay.
   (mutable paused-at)
   ;; scratchpad for places that need to determine whether the player bombed or died since
   ;; this was set to false. always set to true when the player bombs/dies, so it's the
   ;; responsibility of any setup code to set it to false on entry.
   (mutable bombed-or-died)
   ;; frames of screenshake, decremented toward zero each frame a game is running
   (mutable screenshake))
  (sealed #t))

(define (fresh-stage-ctx replay)
  (make-stage-ctx
   '()
   (and (vector? replay) replay)
   (if (vector? replay) 0 -1)
   1
   (make-vector 2048 #f)
   (let ([ret (make-fxvector 2048)])
	 (do [(i 0 (add1 i))]
		 [(= i (fxvector-length ret))]
	   (fxvector-set! ret i i))
	 ret)
   (make-vector 256 #f)
   (make-vector 2048 #f)
   0 180 respawning-max
   -1 0 0 0 0.0 initial-player-y 10000 0 2 3
   (make-pseudo-random-generator)
   0.0 0.0 0.0 0.0
   0.0 0.0 0.0 0.0
   0 0 #f
   (make-vector 4 0.0) (make-vector 4 0.0) #f -1 (cons -1 #f) v2zero #f #f 0))

(define current-chapter 0) ;; informational/debug only
;; Always increments by one per frame no matter what. Should not be used often.
(define true-frames 0)
(define respawning-max 60)
(define show-hitboxes #f)
(define bombing-max 180)
(define bomb-initial-phase-length 60)
(define bomb-noninitial-phase-length (- bombing-max bomb-initial-phase-length))
(define deathbomb-time 10)
(define force-invincible #f)
(define graze-radius 22.0)
(define hit-radius 3.0)
(define vacuum-radius-unfocused 25.0)
(define vacuum-radius-focused 55.0)
(define vacuum-radius-steak 38.0)
(define initial-player-y (- playfield-max-y 20.0))
(define max-focus-frames 10)
(define visual-rng (make-pseudo-random-generator))
(define (centered-roll rng radius)
  (fl- (fl* (roll rng) 2.0 radius)
	   radius))
(define (roll-bool rng)
  (fxzero? (roll rng 2)))
(define (roll-range rng min max) ;; both bounds inclusive
  (fx+ min (roll rng (fx1+ (fx- max min)))))
(define (roll-flrange rng min max)
  (fl+ min (fl* (roll rng) (fl- max min))))
(define (roll-sign rng num)
  (if (roll-bool rng) (fl- num) num))
(define chapter-select 0)
(define spline-editor-positions '#())
(define spline-editor-selected-position 0)

;; stack of active guis, from top priority to lowest
;; only top gui receives input and gets rendered
;; if a stage is active, it is rendered before any gui
(define gui-stack '())
(define (replace-gui gui)
  (if gui
	  (set! gui-stack (list gui))
	  (set! gui-stack '())))

(define-record-type gui
  (fields
   ;; function (self level-pressed, edge-pressed, edge-released) -> void
   handle-input
   ;; function (self) -> void, does any per-frame logic necessary
   tick
   ;; function (self textures fonts) -> void. Draws the gui.
   render))

(define-record-type menu-item
  (fields
   label ;; nullary function -> text to render
   on-select ;; function of gui, run when selected
   ))

(define-record-type pause-gui
  (parent gui)
  (fields
   menu-options ;; vector of menu-item
   (mutable selected-option) ;; index into menu-options
   ;; counts down from 15 to 0 when playing opening animation
   (mutable opening)
   ;; counts up from 1 to 16 when playing closing animation
   ;; this means that "steady state" can be checked by just checking
   ;; whether both variables are zero
   (mutable closing)
   ;; function to run once close animation is done
   (mutable close-fn)))

(define (render-ingame-menu font items selected x start-y step-y size alpha)
  (do [(i 0 (add1 i))]
	  [(>= i (vlen items))]
	(let ([item (vnth items i)]
		  [isel (= i selected)])
	  (raylib:draw-text-ex
	   font
	   ((menu-item-label item))
	   (if isel (fl+ x 15.0) x)
	   (fx2fl (+ start-y (* step-y i))) size 0.0
	   (if isel
		   (override-alpha (selected-color) alpha)
		   (override-alpha -1 alpha))))))

(define-record-type title-gui
  (parent gui)
  (fields
   (mutable open-animation)
   (mutable menu-options)
   (mutable selected-option)
   ;; set to #f if no meteor
   (mutable meteor-x)
   (mutable meteor-y)
   (mutable meteor-facing)
   (mutable meteor-color)))
(define (title-handle-input self inputs)
  (define edge-pressed (inputset-edge-pressed inputs))
  (define opts (title-gui-menu-options self))
  (define selected (title-gui-selected-option self))
  (cond
   [(enum-set-member? (vkey down) edge-pressed)
	(when (< selected (sub1 (vlen opts)))
	  (title-gui-selected-option-set!
	   self
	   (add1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey up) edge-pressed)
	(when (> selected 0)
	  (title-gui-selected-option-set!
	   self
	   (sub1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey shoot) edge-pressed)
	(raylib:play-sound (sebundle-menuselect sounds))
	((menu-item-on-select (vnth opts selected)) self)]
   [(enum-set-member? (vkey bomb) edge-pressed)
	(raylib:play-sound (sebundle-menuback sounds))
	(if (= selected (sub1 (vlen opts))) ;; Quit
		((menu-item-on-select (vnth opts selected)) self)
		(title-gui-selected-option-set! self (sub1 (vlen opts))))]))

(define screen-bounds (make-rectangle 0.0 0.0 640.0 480.0))
(define (draw-title-bg textures tint animate)
  (raylib:clear-background #x000000ff)
  (raylib:draw-texture-pro-fix
   (txbundle-title1 textures)
   0 0 576 324 screen-bounds
   v2zero 0.0 tint)
  (raylib:draw-texture-pro-fix
   (txbundle-title2 textures)
   0 0 576 324 (make-rectangle -150.0 -90.0 1152.0 648.0)
   v2zero 0.0 tint)
  (raylib:draw-texture-pro-fix
   (txbundle-title4 textures)
   0 0 576 324
   (if animate
	   (if (fx< (fxmod true-frames 180) 90)
		   (make-rectangle -50.0 0.0 640.0 480.0)
		   (make-rectangle 40.0 -10.0 640.0 480.0))
	   screen-bounds)
   v2zero 0.0 tint))

(define (title-tick self)
  (define open-anim (title-gui-open-animation self))
  (if (fxpositive? open-anim)
	  (title-gui-open-animation-set! self (fx1- open-anim))
	  (cond
	   [(title-gui-meteor-x self)
		(title-gui-meteor-x-set!
		 self (fl+ (title-gui-meteor-x self)
				   (fl* 5.0 (flcos (title-gui-meteor-facing self)))))
		(title-gui-meteor-y-set!
		 self (fl+ (title-gui-meteor-y self)
				   (fl* 5.0 (flsin (title-gui-meteor-facing self)))))
		(when (and (fl> (title-gui-meteor-x self) 660.0)
				   (fl> (title-gui-meteor-y self) 500.0))
		  (title-gui-meteor-x-set! self #f)
		  (title-gui-meteor-y-set! self #f)
		  (title-gui-meteor-facing-set! self #f)
		  (title-gui-meteor-color-set! self #f))]
	   [(fl< (roll visual-rng) 0.01)
		(title-gui-meteor-x-set! self (fl* -50.0 (roll visual-rng)))
		(title-gui-meteor-y-set! self (fl* -50.0 (roll visual-rng)))
		(title-gui-meteor-facing-set!
		 self (torad (roll-flrange visual-rng 30.0 50.0)))
		(title-gui-meteor-color-set!
		 self (hsv->rgba (fl* 360.0 (roll visual-rng)) 0.72 0.67))])))

(define (draw-meteor x y facing color fade)
  (define dx (flcos facing))
  (define dy (flsin facing))
  (define segments 12)
  (define len-per-segment (fl/ 80.0 (fx2fl segments)))
  (let loop ([sx x]
			 [sy y]
			 [i 0])
	(let ([ex (fl+ sx (fl* len-per-segment dx))]
		  [ey (fl+ sy (fl* len-per-segment dy))]
		  [alpha (eround (lerp 255 16 (/ i (fx1- segments))))])
	  (raylib:draw-line-ex
	   sx sy
	   ex ey 2.0 (fxior color (min alpha fade)))
	  (when (fx< i (fx1- segments))
		(loop ex ey (fx1+ i))))))

(define logo-lerper (bezier-cubic-easing 0.39 0.27 0.35 1.27))
(define (title-render self textures fonts)
  (define anim-t (inexact (- 1 (/ (title-gui-open-animation self) 60))))
  (define fade (eround (lerp 0 255 anim-t)))
  (define tint (packcolor fade fade fade 255))
  (define version-str (string-append "Version " (game-version)
									 "; made with <3 by williewillus"))
  (draw-title-bg textures tint #t)
  (raylib:begin-scissor 0 0 640 348)
  (when (title-gui-meteor-x self)
	(draw-meteor (title-gui-meteor-x self) (title-gui-meteor-y self)
				 (fl+ pi (title-gui-meteor-facing self))
				 (title-gui-meteor-color self)
				 fade))
  (raylib:end-scissor)
  (raylib:draw-texture-rec-fix
   (txbundle-logo-title textures)
   0 0 400 144
   200.0 (lerp 50.0 200.0 (logo-lerper anim-t))
   (override-alpha -1 fade))
  (render-ingame-menu
   (fontbundle-bubblegum40 fonts)
   (title-gui-menu-options self) (title-gui-selected-option self)
   (lerp -60.0 40.0 (ease-out-cubic anim-t))
   180 50 30.0 fade)
  (let-values ([(width height) (raylib:measure-text-ex
								 (fontbundle-cabin20 fonts)
								 version-str
								 20.0 0.0)])
	(raylib:draw-text-ex
	 (fontbundle-cabin20 fonts)
	 version-str
	 (fl- 640.0 width 5.0) (fl- 480.0 height 5.0)
	 20.0 0.0 tint)))
(define want-quit #f)
(define (mk-title-gui)
  (make-title-gui
   title-handle-input title-tick title-render
   60
   (vector
	(make-menu-item
	 (thunk "Game Start")
	 (λ (gui)
	   (start-game)
	   (replace-gui #f)))
	(make-menu-item
	 (thunk "Replay")
	 (λ (_gui) (set! gui-stack (cons (mk-replist-gui #f "") gui-stack))))
	(make-menu-item
	 (thunk "Play Data")
	 (λ (_gui) (set! gui-stack (cons (mk-playdata-gui) gui-stack))))
	(make-menu-item
	 (thunk "Setting")
	 (λ (_gui) (set! gui-stack (cons (mk-setting-gui) gui-stack))))
	(make-menu-item
	 (thunk "Credits")
	 (λ (_gui)
	   (play-music (musbundle-takaramono music))
	   (set! gui-stack (cons (mk-credits-gui #t)
							 gui-stack))))
	(make-menu-item
	 (thunk "Quit")
	 (λ (_gui) (set! want-quit #t))))
   0 #f #f #f #f))

;; Credits are just a list of strings, some with an additional heading marker.
;; Each item takes a constant amount of time to slide on/off and stay on screen.
;; This way, we can always calculate what item should be on screen solely based on the
;; framecounter. All strings are rendered centered.
(define credits-data
  '#(("")
	 (h1 . ("Ojamajo Gensou ~ Magical Stage" "2027/??/??"))
	 (h2 . ("Original Works"))
	 ("Touhou Project --- Team Shanghai Alice"
	  "Ojamajo Doremi --- Toei Animation")
	 (h2 . ("Credits"))
	 ("Lead:                williewillus")
	 ("Music:                   MAHO-Dou")
	 ("Programming:         williewillus")
	 ("Story:               williewillus")
	 ("Portraits & Icon:    williewillus")
	 ("Boss Sprites:                TODO")
	 (h2 . ("External Asset Creators"))
	 ("Enjl (Stage Background)"
	  "Shigeki Nakamura (Spell Backgrounds)"
	  "CraftPix.net (Main Menu Background)")
	 ("Screaming Brain Studios (Credits Background)"
	  "Delirious Steve (Boss Title Flowers)"
	  "GhostPixxells (Steak Sprite)")
	 ("nixxiam (SFX)"
	  "All RyannLib contributors (Bullets, SFX, etc.)")
	 ("Angel Koziupa, Alejandro Paul (Bubblegum Font)"
	  "The Cabin Project Authors (Cabin Font)"
	  "Carrois Type Design (ShareTechMono Font)")
	 (h2 . ("Test Players"))
	 ("manyvonchik"
	  "OmoftheNom"
	  "yeashie")
	 (h2 . ("Greatest Treasures \"Takaramono\" (Special Thanks)"))
	 ("Raylib and Raylib-Extras Developers")
	 ("Chez Scheme Developers")
	 ("Kamefrede, Alwinfy, and Eutro")
	 ("Adorable Plushies (shoutout to Willie and Dumple)")
	 ("Precious Friends and Family")
	 ("...And you!")
	 (h1 . ("Thank You for Playing!!"))))

(define-record-type credits-gui
  (parent gui)
  (fields
   allow-skip
   (mutable fadeout)
   ;; precached text measurements for credits-data
   ;; vector of same length as credits-data, each element is a list:
   ;; (total height . ((width . height) ...))
   ;; calculated on first render
   (mutable measurements)
   (mutable fastforward)
   ;; counts up from 0 when the gui is opened.
   ;; pressing the skip key doubles the rate of counting
   (mutable framecounter)
   (mutable bgscroll)))
(define credits-transition-frames 45)
(define credits-stationary-frames 120)
(define credits-frames-per-item
  (+ credits-transition-frames credits-stationary-frames credits-transition-frames))
(define (credits-at-end self)
  (fx>= (credits-gui-framecounter self)
		(fx+ (fx* credits-frames-per-item (sub1 (vlen credits-data)))
			 credits-transition-frames credits-stationary-frames)))
(define (credits-handle-input self inputs)
  (define level-pressed (inputset-level-pressed inputs))
  (define edge-pressed (inputset-edge-pressed inputs))
  (when (credits-gui-allow-skip self)
	(credits-gui-fastforward-set!
	 self
	 (or (enum-set-member? (vkey skip-dialogue) level-pressed)
		 (and (enum-set-member? (vkey shoot) level-pressed)
			  (not (credits-at-end self))))))
  (when (or (and (credits-gui-allow-skip self)
				 (enum-set-member? (vkey bomb) edge-pressed))
			(and (credits-at-end self)
				 (or (enum-set-member? (vkey shoot) edge-pressed)
					 (enum-set-member? (vkey bomb) edge-pressed))))
	(credits-gui-fadeout-set! self 120)))
(define (credits-tick self)
  (define ff (credits-gui-fastforward self))
  (credits-gui-bgscroll-set! self (fl+ (if ff 1.0 0.5)
									   (credits-gui-bgscroll self)))
  (credits-gui-framecounter-set!
   self (fx+ (credits-gui-framecounter self)
			 (if ff 2 1)))
  (let ([fadeout (credits-gui-fadeout self)])
	(when fadeout
	  (credits-gui-fadeout-set! self (fx1- fadeout))
	  (when (fxzero? fadeout)
		(replace-gui (mk-title-gui))
		(play-music
		 (musbundle-ojamajo-wa-koko-ni-iru music))))))
(define (credits-font-size fonts hsym)
  (case hsym
	[(h1) (values (fontbundle-bubblegum40 fonts) 40.0)]
	[(h2) (values (fontbundle-bubblegum32 fonts) 32.0)]
	[else (values (fontbundle-bubblegum20 fonts) 20.0)]))
(define (credits-get-measurements self fonts)
  (define (compute-measurements)
	(vector-map
	 (λ (item)
	   (define-values (hsym strs-to-render)
		 (if (symbol? (car item))
			 (values (car item) (cdr item))
			 (values #f item)))
	   (define-values (font fontsz) (credits-font-size fonts hsym))
	   (define sizes
		 (map (λ (s)
				(call-with-values
					(thunk
					 (raylib:measure-text-ex font s fontsz 0.0))
				  cons))
			  strs-to-render))
	   (define total-height
		 (fl+ (fx2fl (* (sub1 (length sizes)) 15))
			  (fold-left (λ (acc sz) (fl+ acc (cdr sz))) 0.0 sizes)))
	   (cons total-height sizes))
	 credits-data))
  (or (credits-gui-measurements self)
	  (let ([ms (compute-measurements)])
		(credits-gui-measurements-set! self ms)
		ms)))
(define (credits-render self textures fonts)
  (define cx 320.0)
  (define cy 240.0)
  (define fc (credits-gui-framecounter self))
  (define tex (txbundle-creditsbg textures))
  (define src (make-rectangle (credits-gui-bgscroll self) 0.0 640.0 480.0))
  (define bgfade
	(cond
	 [(credits-gui-fadeout self) =>
	  (λ (fadeout)
		(eround (* (/ fadeout 120) 255)))]
	 [(fx< fc 120)
	  (eround (* (/ fc 120) 255))]
	 [else 255]))
  (define measurements (credits-get-measurements self fonts))
  (define-values (idx0 within-item) (fxdiv-and-mod fc credits-frames-per-item))
  (define idx (fxmin idx0 (sub1 (vlen credits-data))))
  (define item (vnth credits-data idx))
  (define-values (hsym strs-to-render)
	(if (symbol? (car item))
		(values (car item) (cdr item))
		(values #f item)))
  (define-values (font fontsz) (credits-font-size fonts hsym))
  (define-values (total-height strs-measurements)
	(let ([m (vnth measurements idx)])
	  (values (car m) (cdr m))))
  (define txtcolor
	(case hsym
	  [(h2) hazuki-color]
	  [else #xf5f5f500]))
  (define-values (txtalpha0 dy)
	(cond
	 ;; past this point, no more animations and stuff
	 [(credits-at-end self) (values 255 0.0)]
	 [(fx< within-item credits-transition-frames)
	  (let ([t (/ within-item credits-transition-frames)])
		(values (eround (lerp 0 255 t))
				(lerp 40.0 0.0 t)))]
	 [(fx> within-item (+ credits-transition-frames credits-stationary-frames))
	  (let ([t (/ (- within-item credits-transition-frames credits-stationary-frames)
				  credits-transition-frames)])
		(values (eround (lerp 255 0 t))
				(lerp 0.0 -40.0 t)))]
	 [else (values 255 0.0)]))
  (define txtalpha (if (not (= bgfade 255)) bgfade txtalpha0))
  (raylib:draw-texture-pro tex src screen-bounds
						   v2zero 0.0 (packcolor bgfade bgfade bgfade 255))
  (let loop ([y (fl+ cy dy (fl/ total-height -2.0))]
			 [lst strs-to-render]
			 [ms strs-measurements])
	(raylib:draw-text-ex
	 font (car lst)
	 (fl- cx (fl/ (caar ms) 2.0)) y
	 fontsz 0.0 (override-alpha txtcolor txtalpha))
	(unless (null? (cdr lst))
	  (loop (fl+ y 15.0 (cdar ms))
			(cdr lst) (cdr ms)))))
(define (mk-credits-gui allow-skip)
  (make-credits-gui credits-handle-input credits-tick credits-render
					allow-skip #f #f #f 0 0.0))

(define name-max 8)
(define nameinput-per-row 13)
(define-record-type nameinput-gui
  (parent gui)
  (fields
   name
   ;; position of the next char. If pointing past end of name, then no more chars
   ;; can be added.
   (mutable position)
   menu-options
   (mutable selected-option))
  (sealed #t))
(define (nameinput-handle-input self inputs)
  (define edge-pressed (inputset-edge-pressed inputs))
  (define opts (nameinput-gui-menu-options self))
  (define selected (nameinput-gui-selected-option self))
  (cond
   [(enum-set-member? (vkey right) edge-pressed)
	(when (< selected (sub1 (vlen opts)))
	  (nameinput-gui-selected-option-set!
	   self
	   (add1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey left) edge-pressed)
	(when (> selected 0)
	  (nameinput-gui-selected-option-set!
	   self
	   (sub1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey up) edge-pressed)
	(nameinput-gui-selected-option-set!
	 self
	 (max 0 (- selected nameinput-per-row)))
	(raylib:play-sound (sebundle-menuselect sounds))]
   [(enum-set-member? (vkey down) edge-pressed)
	(nameinput-gui-selected-option-set!
	 self
	 (min (sub1 (vlen opts)) (+ selected nameinput-per-row)))
	(raylib:play-sound (sebundle-menuselect sounds))]
   [(enum-set-member? (vkey shoot) edge-pressed)
	(raylib:play-sound (sebundle-menuselect sounds))
	((menu-item-on-select (vnth opts selected)) self)]
   [(enum-set-member? (vkey bomb) edge-pressed)
	(raylib:play-sound (sebundle-menuback sounds))
	(let ([pos (nameinput-gui-position self)])
	  (when (> pos 0)
		(string-set! (nameinput-gui-name self) (sub1 pos) #\nul)
		(nameinput-gui-position-set! self (sub1 pos))))]))
(define (nameinput-render self textures fonts)
  (define name
	(if (= (nameinput-gui-position self) name-max)
		(nameinput-gui-name self)
		(string-append
		 (substring (nameinput-gui-name self)
					0 (nameinput-gui-position self))
		 "_")))
  (define selected (nameinput-gui-selected-option self))
  (define-values (width _)
	(raylib:measure-text-ex
	 (fontbundle-sharetechmono40 fonts)
	 (make-string name-max #\*)
	 40.0 0.0))
  (draw-title-bg textures #x808080ff #f)
  (raylib:draw-text-ex
   (fontbundle-sharetechmono40 fonts) name
   (fl- 320.0 (fl/ width 2.0)) 100.0 40.0 0.0 -1)
  (vector-for-each-indexed
   (λ (i opt)
	 (define-values (row col) (div-and-mod i nameinput-per-row))
	 (define label ((menu-item-label opt)))
	 (raylib:draw-text-ex
	  (fontbundle-sharetechmono30 fonts)
	  (if (string=? " " label) "SP" label)
	  (fx2fl (+ 162 (* col 25)))
	  (fx2fl (+ 200 (* row 25)))
	  30.0 0.0 (if (= selected i) (selected-color) -1)))
   (nameinput-gui-menu-options self)))
;; on-complete: function of the gui that runs when player submits the name
(define (mk-nameinput-gui prefill-name on-complete)
  (define name (make-string name-max #\nul))
  (define (mk-option ch)
	(define label (string ch))
	(make-menu-item
	 (thunk label)
	 (λ (gui)
	   (define pos (nameinput-gui-position gui))
	   (when (< pos name-max)
		 (string-set! (nameinput-gui-name gui) pos ch)
		 (nameinput-gui-position-set! gui (add1 pos))
		 (when (= (add1 pos) name-max)
		   (nameinput-gui-selected-option-set!
			gui (sub1 (vlen (nameinput-gui-menu-options gui)))))))))
  (define menu-options
	(vector-append
	 (list->vector (map (λ (i)
						  (mk-option (integer->char (+ i (char->integer #\A)))))
						(iota 26)))
	 (list->vector (map (λ (i)
						  (mk-option (integer->char (+ i (char->integer #\a)))))
						(iota 26)))
	 (list->vector (map (λ (i)
						  (mk-option (integer->char (+ i (char->integer #\0)))))
						(iota 10)))
	 (vector-map mk-option '#(#\? #\! #\# #\* #\. #\[ #\]
							  #\+ #\- #\= #\< #\> #\/ #\\ #\~
							  #\space))
	 (vector (make-menu-item
			  (thunk "Done")
			  on-complete))))
  (string-copy! prefill-name 0 name 0 (string-length prefill-name))
  (make-nameinput-gui
   nameinput-handle-input values nameinput-render
   name (string-length prefill-name)
   menu-options
   ;; preselect Done if full length name prefilled
   (if (= (string-length prefill-name) name-max) (fx1- (vlen menu-options)) 0)))
(define (nameinput-final-name ni-gui)
  (if (zero? (nameinput-gui-position ni-gui))
	  "Nanashi"
	  (substring
	   (nameinput-gui-name ni-gui)
	   0 (nameinput-gui-position ni-gui))))

(define replay-pages 10)
(define replays-per-page 10)
(define-record-type replist-gui
  (parent gui)
  (fields
   ;; if saving a new replay, the (score-entry . records) to save,
   ;; otherwise #f
   records-to-save
   ;; if saving a new replay, prefill this name when selecting an empty slot
   prefill-name
   (mutable selected-page)
   (mutable selected-row)
   ;; when the page is changed, we read in the data for the page of replays
   ;; and populate it here. List of length replays-per-page, each value
   ;; is either #f (nothing in the slot) or the score-entry struct from the
   ;; replay header.
   (mutable cached-data))
  (sealed #t))
(define (rep-path page row)
  (define id (+ row (* page replays-per-page)))
  (format "replays/slot~2,'0d.rep" id))

(define (replist-refresh self)
  (define page (replist-gui-selected-page self))
  (replist-gui-cached-data-set!
   self
   (map
	(λ (i)
	  (define path (rep-path page i))
	  (and (file-exists? path)
		   ;; read the score entry from the first datum of the replay
		   (guard (_ [else #f])
			 (with-input-from-file path read))))
	(iota replays-per-page))))
(define (replist-handle-input self inputs)
  (cond
   [(enum-set-member? (vkey bomb) (inputset-edge-pressed inputs))
	(raylib:play-sound (sebundle-menuback sounds))
	(if (replist-gui-records-to-save self)
		(let ([cleared (score-entry-cleared
						(car (replist-gui-records-to-save self)))])
		  (if cleared
			  (begin
				;; allow skipping only if it's the second or later clear
				(replace-gui (mk-credits-gui
							  (fx> (assqdr 'games-cleared play-data) 1)))
				(play-music (musbundle-takaramono music)))
			  (begin
				(replace-gui (mk-title-gui))
				(play-music (musbundle-ojamajo-wa-koko-ni-iru music)))))
		(set! gui-stack (remq self gui-stack)))]
   [(enum-set-member? (vkey left) (inputset-edge-pressed inputs))
	(when (> (replist-gui-selected-page self) 0)
	  (raylib:play-sound (sebundle-menuselect sounds))
	  (replist-gui-selected-page-set!
	   self
	   (sub1 (replist-gui-selected-page self)))
	  (replist-refresh self))]
   [(enum-set-member? (vkey right) (inputset-edge-pressed inputs))
	(when (< (replist-gui-selected-page self) (sub1 replay-pages))
	  (raylib:play-sound (sebundle-menuselect sounds))
	  (replist-gui-selected-page-set!
	   self
	   (add1 (replist-gui-selected-page self)))
	  (replist-refresh self))]
   [(enum-set-member? (vkey up) (inputset-edge-pressed inputs))
	(when (> (replist-gui-selected-row self) 0)
	  (raylib:play-sound (sebundle-menuselect sounds))
	  (replist-gui-selected-row-set!
	   self
	   (sub1 (replist-gui-selected-row self))))]
   [(enum-set-member? (vkey down) (inputset-edge-pressed inputs))
	(when (< (replist-gui-selected-row self) (sub1 replays-per-page))
	  (raylib:play-sound (sebundle-menuselect sounds))
	  (replist-gui-selected-row-set!
	   self
	   (add1 (replist-gui-selected-row self))))]
   [(enum-set-member? (vkey shoot) (inputset-edge-pressed inputs))
	(if (replist-gui-records-to-save self)
		(let* ([path (rep-path (replist-gui-selected-page self)
							   (replist-gui-selected-row self))]
			   [tmppath (string-append path ".tmp")]
			   [entry (car (replist-gui-records-to-save self))]
			   [records (cdr (replist-gui-records-to-save self))]
			   [ni-gui
				(mk-nameinput-gui
				 (replist-gui-prefill-name self)
				 (λ (ni-gui)
				   (define real-entry
					 (make-score-entry
					  (nameinput-final-name ni-gui)
					  (score-entry-score entry)
					  (score-entry-unixtime entry)
					  (score-entry-cleared entry)
					  (game-version)))
				   (with-output-to-file tmppath
					 (thunk
					  (write real-entry)
					  (newline)
					  (for-each (λ (r) (write r) (newline))
								records))
					 'truncate)
				   (move-file tmppath path)
				   (raylib:play-sound (sebundle-extend sounds))
				   (replist-refresh self)
				   (set! gui-stack (cdr gui-stack))))])
		  (set! gui-stack (cons ni-gui gui-stack)))
		(let* ([path (rep-path (replist-gui-selected-page self)
							   (replist-gui-selected-row self))]
			   [rep (read-replay path)])
		  (if rep
			  (begin
				(raylib:play-sound (sebundle-menuselect sounds))
				(start-replay rep)
				(replace-gui #f))
			  (raylib:play-sound (sebundle-invalid sounds)))))]))
(define (replist-render self textures fonts)
  (define title (if (replist-gui-records-to-save self)
					"Select Slot" "Watch Elegant Replays"))
  (define-values (twidth _theight)
	(raylib:measure-text-ex
	 (fontbundle-bubblegum40 fonts)
	 title
	 40.0 0.0))
  (define page (replist-gui-selected-page self))
  (define page-str
	(format "~a ~2,'0d / ~2,'0d ~a"
			(if (positive? page) "<--" "   ")
			(add1 page)
			replay-pages
			(if (< page (sub1 replay-pages)) "-->" "   ")))
  (define-values (pgwidth _pgheight)
	(raylib:measure-text-ex
	 (fontbundle-sharetechmono20 fonts)
	 page-str 20.0 0.0))
  (define version-warning
	(let ([entry (list-ref (replist-gui-cached-data self)
						   (replist-gui-selected-row self))])
	  (and entry
		   (not (string=? (score-entry-version entry) (game-version)))
		   (format "** This replay was saved in version ~s **"
				   (score-entry-version entry)))))
  (define-values (vwarnwidth _vwarnheight)
	(if version-warning
		(raylib:measure-text-ex (fontbundle-cabin20 fonts) version-warning 20.0 0.0)
		(values 0.0 0.0)))
  (draw-title-bg textures #x808080ff #f)
  (raylib:draw-rectangle-lines 20 70 (- 640 40) (- 480 200) -1)
  (raylib:draw-text-ex
   (fontbundle-bubblegum40 fonts) title
   (fl- 320.0 (fl/ twidth 2.0)) 15.0 40.0 0.0 -1)
  (raylib:draw-text-ex
   (fontbundle-sharetechmono20 fonts) page-str
   (fl- 320.0 (fl/ pgwidth 2.0)) 370.0 20.0 0.0 -1)
  (draw-scores fonts (replist-gui-cached-data self)
			   (replist-gui-selected-row self))
  (raylib:draw-text-ex
   (fontbundle-cabin20 fonts) version-warning
   (fl- 320.0 (fl/ vwarnwidth 2.0)) 400.0 20.0 0.0 #xff0000ff))
(define (mk-replist-gui to-save prefill-name)
  (define result
	(make-replist-gui
	 replist-handle-input
	 values
	 replist-render
	 to-save prefill-name
	 0 0 '()))
  (replist-refresh result)
  result)

(define-record-type playdata-gui
  (parent gui)
  (fields (mutable spellhist))
  (sealed #t))
(define (playdata-handle-input self inputs)
  (define edge-pressed (inputset-edge-pressed inputs))
  (cond
   [(or (enum-set-member? (vkey bomb) edge-pressed)
		(enum-set-member? (vkey pause) edge-pressed))
	(raylib:play-sound (sebundle-menuback sounds))
	(set! gui-stack (cdr gui-stack))]
   [(enum-set-member? (vkey shoot) edge-pressed)
	(raylib:play-sound (sebundle-menuselect sounds))
	(playdata-gui-spellhist-set!
	 self
	 (not (playdata-gui-spellhist self)))]))
(define (playdata-draw-spellhist self textures fonts)
  (define bubblegum (fontbundle-bubblegum20 fonts))
  (define cabin (fontbundle-cabin20 fonts))
  (define history (assqdr 'spell-history play-data))
  (let loop ([i 0]
			 [y 90.0])
	(let*-values ([(history) (vnth history i)]
				  [(spell) (vnth spells i)]
				  [(history-str) (format "~2,'0d / ~2,'0d"
										 (car history) (cdr history))]
				  [(color)
				   (if (zero? (cdr history))
					   -1
					   (case i
						 [(0 1) doremi-color]
						 [(10) group-color]
						 [else (case (spell-descriptor-bgid spell)
								 [(doremi) doremi-color]
								 [(hazuki) hazuki-color]
								 [(aiko) aiko-color]
								 [(group) group-color])]))]
				  [(name)
				   (if (zero? (cdr history))
					   "???"
					   (spell-descriptor-name spell))]
				  [(_ height)
				   (raylib:measure-text-ex bubblegum name 20.0 0.0)]
				  [(hwidth _)
				   (raylib:measure-text-ex cabin history-str 20.0 0.0)])
	  (raylib:draw-text-ex bubblegum name
						   40.0 y 20.0 0.0 color)
	  (raylib:draw-text-ex cabin history-str
						   ;; screenwidth - to box - within box - text width
						   (fl- 640.0 20.0 20.0 hwidth)
						   y 20.0 0.0 color)
	  (when (< i (sub1 (vlen spells)))
		(loop (add1 i) (+ y height))))))
(define (draw-scores fonts score-entries selected)
  (define bubblegum (fontbundle-bubblegum24 fonts))
  (define cabin (fontbundle-cabin24 fonts))
  (let loop ([cur score-entries]
			 [i 0]
			 [y 90.0])
	(unless (>= i 10)
	  (let*-values ([(color) (if (eq? selected i) (selected-color) -1)]
					[(entry) (if (null? cur) #f (car cur))]
					[(name)
					 (if entry
						 (score-entry-name entry)
						 "--------")]
					[(time) (if entry
								(->> (score-entry-unixtime entry)
									 (make-time 'time-utc 0)
									 (time-utc->date)
									 (date-and-time))
								"")]
					[(score)
					 (if entry
						 (format "~:d~a" (score-entry-score entry)
								 (if (score-entry-cleared entry) " (C)" ""))
						 "0")]
					[(_ nheight)
					 (raylib:measure-text-ex bubblegum name 24.0 0.0)]
					[(swidth _)
					 (raylib:measure-text-ex cabin score 24.0 0.0)])
		(raylib:draw-text-ex bubblegum name
							 40.0 y 24.0 0.0 color)
		(unless (zero? (string-length time))
		  (raylib:draw-text-ex cabin time
							   200.0
							   y 24.0 0.0 color))
		(raylib:draw-text-ex cabin score
							 ;; screenwidth - to box - within box - text width
							 (fl- 640.0 20.0 20.0 swidth)
							 y 24.0 0.0 color)
		(loop (if (null? cur) cur (cdr cur)) (add1 i) (+ y nheight))))))
(define (playdata-render self textures fonts)
  (define bubblegum (fontbundle-bubblegum40 fonts))
  (define cabin (fontbundle-cabin24 fonts))
  (define-values (title-width title-height)
	(raylib:measure-text-ex bubblegum "Play Data" 40.0 0.0))
  (define play-secs0 (eround (/ (assqdr 'play-frames play-data) 60)))
  (define-values (play-mins0 play-secs)
	(div-and-mod play-secs0 60))
  (define-values (play-hrs play-mins)
	(div-and-mod play-mins0 60))
  (draw-title-bg textures #x808080ff #f)
  (raylib:draw-text-ex bubblegum "Play Data"
					   (fl- (/ 640.0 2.0) (fl/ title-width 2.0))
					   15.0 40.0 0.0 -1)
  (raylib:draw-rectangle-lines 20 70 (- 640 40) (- 480 200) -1)
  (let*-values ([(playtime-str) (format "Play Time: ~2,'0d:~2,'0d:~2,'0d"
										play-hrs play-mins play-secs)]
				[(pwidth pheight)
				 (raylib:measure-text-ex cabin playtime-str
										 24.0 0.0)]
				[(started-str) (format "Games Started: ~d"
									   (assqdr 'games-started play-data))]
				[(swidth sheight)
				 (raylib:measure-text-ex cabin started-str
										 24.0 0.0)]
				[(clr-str) (format "Games Cleared: ~d"
								   (assqdr 'games-cleared play-data))]
				[(cwidth _)
				 (raylib:measure-text-ex cabin clr-str
										 24.0 0.0)])
	(raylib:draw-text-ex cabin playtime-str
						 (fl- (/ 640.0 2.0) (fl/ pwidth 2.0))
						 370.0 24.0 0.0 -1)
	(raylib:draw-text-ex cabin started-str
						 (fl- (/ 640.0 2.0) (fl/ swidth 2.0))
						 (fl+ 370.0 pheight) 24.0 0.0 -1)
	(raylib:draw-text-ex cabin clr-str
						 (fl- (/ 640.0 2.0) (fl/ cwidth 2.0))
						 (fl+ 370.0 pheight sheight) 24.0 0.0 -1))
  (if (playdata-gui-spellhist self)
	  (playdata-draw-spellhist self textures fonts)
	  (draw-scores fonts (assqdr 'hiscore play-data) #f)))
(define (mk-playdata-gui)
  (make-playdata-gui playdata-handle-input values playdata-render #f))

(define-record-type setting-gui
  (parent gui)
  (fields
   menu-options
   (mutable selected-option))
  (sealed #t))

(define (handle-window-resize old new)
  (unless (eq? old new)
	(if (eq? new (window-mode borderless))
		(begin
		  (raylib:set-window-size-to-monitor)
		  (raylib:toggle-borderless-windowed))
		(begin
		  (when (eq? old (window-mode borderless))
			(raylib:toggle-borderless-windowed))
		  (window-mode-case new
			[(w640x480) (raylib:set-window-size 640 480)]
			[(w960x720) (raylib:set-window-size 960 720)]
			[(w1280x960) (raylib:set-window-size 1280 960)]
			[(w1440x1080) (raylib:set-window-size 1440 1080)])))))

(define (setting-handle-input self inputs)
  (define edge-pressed (inputset-edge-pressed inputs))
  (define edge-pressed-raw (inputset-edge-pressed-raw inputs))
  (define opts (setting-gui-menu-options self))
  (define selected (setting-gui-selected-option self))
  (cond
   [(enum-set-member? (vkey down) edge-pressed)
	(when (< selected (sub1 (vlen opts)))
	  (setting-gui-selected-option-set!
	   self
	   (add1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey up) edge-pressed)
	(when (> selected 0)
	  (setting-gui-selected-option-set!
	   self
	   (sub1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey left) edge-pressed)
	(cond
	 [(and (= selected 2) (not (eq? (window-mode w640x480)
									(assqdr 'window-mode config))))
	  (let* ([cell (assq 'window-mode config)]
			 [old (cdr cell)]
			 [new (window-mode-case old
					[(w960x720) (window-mode w640x480)]
					[(w1280x960) (window-mode w960x720)]
					[(w1440x1080) (window-mode w1280x960)]
					[(borderless) (window-mode w1440x1080)])])
		(set-cdr! cell new)
		(save-config config)
		(handle-window-resize old new))]
	 [(= selected 4) (decrease-sound-volume)]
	 [(= selected 5) (decrease-music-volume)])]
   [(enum-set-member? (vkey right) edge-pressed)
	(cond
	 [(and (= selected 2) (not (eq? (window-mode borderless)
									(assqdr 'window-mode config))))
	  (let* ([cell (assq 'window-mode config)]
			 [old (cdr cell)]
			 [new (window-mode-case old
					[(w640x480) (window-mode w960x720)]
					[(w960x720) (window-mode w1280x960)]
					[(w1280x960) (window-mode w1440x1080)]
					[(w1440x1080) (window-mode borderless)])])
		(set-cdr! cell new)
		(save-config config)
		(handle-window-resize old new))]
	 [(= selected 4) (increase-sound-volume)]
	 [(= selected 5) (increase-music-volume)])]
   [(enum-set-member? (vkey shoot) edge-pressed)
	(raylib:play-sound (sebundle-menuselect sounds))
	((menu-item-on-select (vnth opts selected)) self)]
   [(enum-set-member? (vkey bomb) edge-pressed)
	(raylib:play-sound (sebundle-menuback sounds))
	(if (= selected 0) ;; Back
		((menu-item-on-select (vnth opts selected)) self)
		(setting-gui-selected-option-set! self 0))]))
(define (setting-gui-tick self)
  (define selected (setting-gui-selected-option self))
  (when (and (fx= selected 4) (fxzero? (fxmod true-frames 90)))
	(raylib:play-sound (sebundle-playerdie sounds))))
(define (setting-render self textures fonts)
  (define items (setting-gui-menu-options self))
  (define selected (setting-gui-selected-option self))
  (define start-y 100)
  (define step-y 20)
  (draw-title-bg textures #x808080ff #f)
  (let*-values ([(title) "Fiddle Some Knobs"]
				[(twidth _theight)
				 (raylib:measure-text-ex
				  (fontbundle-bubblegum40 fonts)
				  title
				  40.0 0.0)])
	(raylib:draw-text-ex
	 (fontbundle-bubblegum40 fonts) title
	 (fl- 320.0 (fl/ twidth 2.0)) 15.0 40.0 0.0 -1))
  (do [(i 0 (add1 i))]
	  [(>= i (vlen items))]
	(raylib:draw-text-ex
	 (fontbundle-bubblegum24 fonts)
	 ((menu-item-label (vnth items i)))
	 40.0 (fx2fl (+ start-y (* step-y i))) 24.0 0.0
	 (if (= i selected) (selected-color) -1))))

(define-record-type keybind-menu-item
  (parent menu-item)
  (fields vk)
  (sealed #t))

(define (mk-setting-gui)
  (make-setting-gui
   setting-handle-input setting-gui-tick setting-render
   (vector
	(make-menu-item
	 (thunk "Back")
	 (λ (_gui) (set! gui-stack (cdr gui-stack))))
	(make-menu-item
	 (thunk "Reset to default")
	 (λ (_gui)
	   (define old-window (assqdr 'window-mode config))
	   (set! config (reset-config))
	   (handle-window-resize old-window (assqdr 'window-mode config))
	   (refresh-keybindings)
	   (refresh-padmappings)
	   (update-music-volumes)
	   (update-sound-volumes)))
	(make-menu-item
	 (thunk (string-append "Window Resolution: < "
						   (window-mode-name (assqdr 'window-mode config)) " >"))
	 (λ (_gui) (void)))
	(make-menu-item
	 (thunk (string-append "Scaling Mode: "
						   (scaling-mode-name (assqdr 'scaling-mode config))))
	 (λ (_gui)
	   (let ([p (assq 'scaling-mode config)])
		 (set-cdr!
		  p
		  (scaling-mode-complete-case (cdr p)
			[(nearest)
			 (scaling-mode linear)]
			[(linear) (scaling-mode nearest)]))
		 (set! render-target-scaling-dirty #t)
		 (save-config config))))
	(make-menu-item
	 (thunk
	  (string-append "SFX Volume: < "
					 (number->string (assqdr 'sfx-vol config))
					 " >"))
	 (λ (_gui) (void)))
	(make-menu-item
	 (thunk
	  (string-append "Music Volume: < "
					 (number->string (assqdr 'music-vol config))
					 " >"))
	 (λ (_gui) (void)))
	(make-menu-item
	 (thunk "Key Config")
	 (λ (_gui) (set! gui-stack (cons (mk-keyconfig-gui) gui-stack))))
	(make-menu-item
	 (thunk "Gamepad Config")
	 (λ (_gui) (set! gui-stack (cons (mk-padconfig-gui) gui-stack)))))
   0))

(define-record-type keyconfig-gui
  (parent gui)
  (fields
   (mutable menu-options)
   (mutable selected-option)
   (mutable waiting-for-rebind))
  (sealed #t))

(define (keyconfig-handle-input self inputs)
  (define edge-pressed (inputset-edge-pressed inputs))
  (define edge-pressed-raw (inputset-edge-pressed-raw inputs))
  (define opts (keyconfig-gui-menu-options self))
  (define selected (keyconfig-gui-selected-option self))
  (cond
   [(and (keyconfig-gui-waiting-for-rebind self)
		 (keybind-menu-item? (vnth opts selected)))
	(when (not (eq? '() edge-pressed-raw))
	  (let* ([opt (vnth opts selected)]
			 [vk (keybind-menu-item-vk opt)]
			 [k (car edge-pressed-raw)]
			 [binds (assqdr 'keybindings config)]
			 [pair (assq vk binds)]
			 [conflict (find (λ (p) (= k (cdr p))) binds)])
		(when conflict ;; swap
		  (set-cdr! conflict (cdr pair)))
		(set-cdr! pair k))
	  (raylib:play-sound (sebundle-menuselect sounds))
	  (save-config config)
	  (refresh-keybindings)
	  (keyconfig-gui-waiting-for-rebind-set! self #f))]
   [(enum-set-member? (vkey down) edge-pressed)
	(when (< selected (sub1 (vlen opts)))
	  (keyconfig-gui-selected-option-set!
	   self
	   (add1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey up) edge-pressed)
	(when (> selected 0)
	  (keyconfig-gui-selected-option-set!
	   self
	   (sub1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey shoot) edge-pressed)
	(raylib:play-sound (sebundle-menuselect sounds))
	((menu-item-on-select (vnth opts selected)) self)]
   [(enum-set-member? (vkey bomb) edge-pressed)
	(raylib:play-sound (sebundle-menuback sounds))
	(if (= selected 0) ;; Back
		((menu-item-on-select (vnth opts selected)) self)
		(keyconfig-gui-selected-option-set! self 0))]))

(define (keyconfig-render self textures fonts)
  (define items (keyconfig-gui-menu-options self))
  (define selected (keyconfig-gui-selected-option self))
  (define start-y 100)
  (define step-y 20)
  (draw-title-bg textures #x808080ff #f)
  (let*-values ([(title) "Fiddle Some Knobs"]
				[(twidth _theight)
				 (raylib:measure-text-ex
				  (fontbundle-bubblegum40 fonts)
				  title
				  40.0 0.0)])
	(raylib:draw-text-ex
	 (fontbundle-bubblegum40 fonts) title
	 (fl- 320.0 (fl/ twidth 2.0)) 15.0 40.0 0.0 -1))
  (do [(i 0 (add1 i))]
	  [(>= i (vlen items))]
	(raylib:draw-text-ex
	 (fontbundle-bubblegum24 fonts)
	 ((menu-item-label (vnth items i)))
	 40.0 (fx2fl (+ start-y (* step-y i))) 24.0 0.0
	 (if (and (= i selected)
			  (or (not (keyconfig-gui-waiting-for-rebind self))
				  (fx< (fxmod true-frames 14) 7)))
		 (selected-color)
		 -1))))

(define (mk-keyconfig-gui)
  (make-keyconfig-gui
   keyconfig-handle-input values keyconfig-render
   (vector-append
	(vector (make-menu-item
			 (thunk "Back")
			 (λ (_gui) (set! gui-stack (cdr gui-stack)))))
	(list->vector
	 (map
	  (λ (vk)
		(make-keybind-menu-item
		 (thunk
		  (let ()
			(string-append (string-titlecase (symbol->string vk))
						   ": "
						   (key-name
							(assqdr vk (assqdr 'keybindings config))))))
		 (λ (gui) (keyconfig-gui-waiting-for-rebind-set! gui #t))
		 vk))
	  (enum-set->list (enum-set-universe empty-vkeys)))))
   0 #f))

(define pad-supported-vkeys
  (-> (vkeys up right down left focus shoot bomb pause)
	  enum-set->list
	  list->vector))
(define-record-type padconfig-gui
  (parent gui)
  (fields
   (mutable menu-options)
   (mutable selected-option)
   (mutable rebind-buffer))
  (sealed #t))
(define (padconfig-handle-input self inputs)
  (define edge-pressed (inputset-edge-pressed inputs))
  (define edge-pressed-gamepad-raw (inputset-edge-pressed-gamepad-raw inputs))
  (define opts (padconfig-gui-menu-options self))
  (define selected (padconfig-gui-selected-option self))
  (cond
   [(padconfig-gui-rebind-buffer self) =>
	(λ (buf)
	  (when (not (eq? '() edge-pressed-gamepad-raw))
		(let ([next-index (vector-index 0 buf)])
		  (vector-set! buf next-index (car edge-pressed-gamepad-raw))
		  (when (= next-index (sub1 (vlen pad-supported-vkeys)))
			(let ([p (assq 'padmappings config)])
			  (set-cdr! p (-> (vector-map cons pad-supported-vkeys buf)
							  vector->list))
			  (save-config config)
			  (refresh-padmappings))
			(padconfig-gui-rebind-buffer-set! self #f)
			(raylib:play-sound (sebundle-extend sounds))))))]
   [(enum-set-member? (vkey down) edge-pressed)
	(when (< selected (sub1 (vlen opts)))
	  (padconfig-gui-selected-option-set!
	   self
	   (add1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey up) edge-pressed)
	(when (> selected 0)
	  (padconfig-gui-selected-option-set!
	   self
	   (sub1 selected))
	  (raylib:play-sound (sebundle-menuselect sounds)))]
   [(enum-set-member? (vkey left) edge-pressed)
	(cond
	 [(= selected 1)
	  (let ([p (assq 'gamepad-id config)])
		(when (> (cdr p) 0)
		  (set-cdr! p (sub1 (cdr p)))
		  (save-config config)))]
	 [(or (= selected 2) (= selected 3))
	  (let* ([p (assq (if (= selected 2) 'x-deadzone 'y-deadzone) config)])
		(when (fl> (cdr p) 0.0)
		  (set-cdr! p (flmax 0.0 (fl- (cdr p) 0.05)))
		  (save-config config)))])]
   [(enum-set-member? (vkey right) edge-pressed)
	(cond
	 [(= selected 1)
	  (let ([p (assq 'gamepad-id config)])
		(when (< (cdr p) 3) ;; default hardcoded max gamepad limit of 4 in raylib
		  (set-cdr! p (add1 (cdr p)))
		  (save-config config)))]
	 [(or (= selected 2) (= selected 3))
	  (let ([p (assq (if (= selected 2) 'x-deadzone 'y-deadzone) config)])
		(when (fl< (cdr p) 1.0)
		  (set-cdr! p (flmin 1.0 (fl+ (cdr p) 0.05)))
		  (save-config config)))])]
   [(enum-set-member? (vkey shoot) edge-pressed)
	(raylib:play-sound (sebundle-menuselect sounds))
	((menu-item-on-select (vnth opts selected)) self)]
   [(enum-set-member? (vkey bomb) edge-pressed)
	(raylib:play-sound (sebundle-menuback sounds))
	(if (= selected 0) ;; Back
		((menu-item-on-select (vnth opts selected)) self)
		(padconfig-gui-selected-option-set! self 0))]))
(define (padconfig-render self textures fonts)
  (define items (padconfig-gui-menu-options self))
  (define selected (padconfig-gui-selected-option self))
  (define start-y 100)
  (define step-y 20)
  (draw-title-bg textures #x808080ff #f)
  (let*-values ([(title) "Fiddle Some Knobs"]
				[(twidth _theight)
				 (raylib:measure-text-ex
				  (fontbundle-bubblegum40 fonts)
				  title
				  40.0 0.0)])
	(raylib:draw-text-ex
	 (fontbundle-bubblegum40 fonts) title
	 (fl- 320.0 (fl/ twidth 2.0)) 15.0 40.0 0.0 -1))
  (do [(i 0 (add1 i))]
	  [(>= i (vlen items))]
	(raylib:draw-text-ex
	 (fontbundle-bubblegum24 fonts)
	 ((menu-item-label (vnth items i)))
	 40.0 (fx2fl (+ start-y (* step-y i))) 24.0 0.0
	 (if (= i selected) (selected-color) -1)))

  (let ([rebind-idx (and (padconfig-gui-rebind-buffer self)
						 (vector-index 0 (padconfig-gui-rebind-buffer self)))]
		[mappings (assqdr 'padmappings config)])
	(do [(i 0 (add1 i))]
		[(>= i (vlen pad-supported-vkeys))]
	  (raylib:draw-text-ex
	   (fontbundle-bubblegum24 fonts)
	   (format "~a: ~a"
			   (string-titlecase (symbol->string (vnth pad-supported-vkeys i)))
			   (if (padconfig-gui-rebind-buffer self)
				   (vnth (padconfig-gui-rebind-buffer self) i)
				   (assqdr (vnth pad-supported-vkeys i) mappings)))
	   40.0 (fx2fl (+ 220 (* step-y i))) 24.0 0.0
	   (if (and rebind-idx
				(= i rebind-idx)
				(fx< (fxmod true-frames 14) 7))
		   (selected-color)
		   -1)))))
(define (mk-padconfig-gui)
  (make-padconfig-gui
   padconfig-handle-input values padconfig-render
   (vector
	(make-menu-item
	 (thunk "Back")
	 (λ (_gui) (set! gui-stack (cdr gui-stack))))
	(make-menu-item
	 (thunk (format "Selected Gamepad: < ~d (~a) >"
					(assqdr 'gamepad-id config)
					(let ([n (raylib:get-gamepad-name (assqdr 'gamepad-id config))])
					  (if (zero? (string-length n)) "Unknown Gamepad" n))))
	 (λ (_gui) (void)))
	(make-menu-item
	 (thunk
	  (string-append "X deadzone: < "
					 (format "~,2f" (assqdr 'x-deadzone config))
					 " >"))
	 (λ (_gui) (void)))
	(make-menu-item
	 (thunk
	  (string-append "Y deadzone: < "
					 (format "~,2f" (assqdr 'y-deadzone config))
					 " >"))
	 (λ (_gui) (void)))
	(make-menu-item
	 (thunk "Remap all")
	 (λ (gui) (padconfig-gui-rebind-buffer-set!
			   gui (make-vector (vlen pad-supported-vkeys) 0)))))
   0 #f))

(define menu-animate-dur 10)
(define-enumeration pausetype
  (normal ;; unpauseable
   gameclear ;; pretty much same as gameover but with happier title
   gameover
   replay replaydone) ;; replay gameover is also replaydone
  pausetypes)
(define replay-pausetypes (pausetypes replay replaydone))

(define (mk-scoresave-nameinput-gui score time records cleared)
  (mk-nameinput-gui
   ""
   (λ (ni-gui)
	 (define hiscore (assq 'hiscore play-data))
	 (define name (nameinput-final-name ni-gui))
	 (define entry (make-score-entry name score time cleared (game-version)))
	 (set-cdr!
	  hiscore
	  (list-sort
	   (λ (a b) (> (score-entry-score a)
				   (score-entry-score b)))
	   (cons entry (cdr hiscore))))
	 (save-play-data play-data)
	 (raylib:play-sound (sebundle-extend sounds))
	 (replace-gui (mk-replist-gui (cons entry records) name)))))

(define (mk-pause-gui type)
  (define (unpause gui)
	(set! gui-stack (remq gui gui-stack))
	(when current-music
	  (raylib:resume-music-stream current-music)))
  (define (restart gui)
	(if (is-liveplay)
		(start-game)
		(start-replay (stage-ctx-replay-records current-stage-ctx)))
	(set! gui-stack (remq gui gui-stack)))
  (define (quit gui save)
	(define score current-score)
	(define time (time-second (current-time 'time-utc)))
	(define records (reverse! (stage-ctx-replay-output current-stage-ctx)))
	(when (is-liveplay)
	  (update-play-time))
	(kill-all-tasks)
	(vector-fill! live-particles #f)
	(set! current-stage-ctx #f)
	(if save
		(begin
		  (replace-gui (mk-scoresave-nameinput-gui
						score time records
						(eq? (pausetype gameclear) type)))
		  (unless (eq? (pausetype gameover) type)
			;; Gameover will have already started playing the music
			(play-music (musbundle-lupinasu-no-komoriuta-piano music))))
		(begin
		  (replace-gui (mk-title-gui))
		  (play-music (musbundle-ojamajo-wa-koko-ni-iru music)))))
  (define (pause-gui-handle-input self inputs)
	(define edge-pressed (inputset-edge-pressed inputs))
	(define opts (pause-gui-menu-options self))
	(define selected (pause-gui-selected-option self))
	(and (not (or (> (pause-gui-opening self) 0)
				  (> (pause-gui-closing self) 0)))
		 (cond
		  [(and (enum-set-member? (vkey pause) edge-pressed)
				(not (memq type '(gameclear gameover))))
		   (pause-gui-close-fn-set! self (thunk (unpause self)))
		   (pause-gui-closing-set! self 1)]
		  [(enum-set-member? (vkey quick-restart) edge-pressed)
		   (raylib:play-sound (sebundle-menuselect sounds))
		   ;; Highlight the selected one just so it's obvious what happened
		   (pause-gui-selected-option-set!
			self
			;; restart is always the last option on the menu
		    (sub1 (vlen opts)))
		   ((menu-item-on-select
			 (vnth opts (pause-gui-selected-option self)))
			self)]
		  [(enum-set-member? (vkey quick-quit) edge-pressed)
		   (raylib:play-sound (sebundle-menuselect sounds))
		   ;; Highlight the selected one just so it's obvious what happened
		   (pause-gui-selected-option-set!
			self
			(case type
			  [(normal replay) 1]
			  [(gameclear gameover replaydone) 0]))
		   ((menu-item-on-select
			 (vnth opts (pause-gui-selected-option self)))
			self)]
		  [(enum-set-member? (vkey down) edge-pressed)
		   (when (< selected (sub1 (vlen opts)))
			 (pause-gui-selected-option-set!
			  self
			  (add1 selected))
			 (raylib:play-sound (sebundle-menuselect sounds)))]
		  [(enum-set-member? (vkey up) edge-pressed)
		   (when (> selected 0)
			 (pause-gui-selected-option-set!
			  self
			  (sub1 selected))
			 (raylib:play-sound (sebundle-menuselect sounds)))]
		  [(enum-set-member? (vkey shoot) edge-pressed)
		   (raylib:play-sound (sebundle-menuselect sounds))
		   ((menu-item-on-select (vnth opts selected)) self)])))
  (define (pause-gui-tick self)
	(define opening (pause-gui-opening self))
	(define closing (pause-gui-closing self))
	(define progress
	  (cond
	   [(> opening 0)
		(- 1 (/ opening menu-animate-dur))]
	   [(> closing 0)
	    (- 1 (/ closing menu-animate-dur))]
	   [else 1]))
	(when (> opening 0)
	  (pause-gui-opening-set! self (sub1 opening)))
	(when (> closing 0)
	  (pause-gui-closing-set! self (add1 closing))
	  (when (= closing menu-animate-dur)
	    ((pause-gui-close-fn self)))))
  (define (pause-gui-render self textures fonts)
	(define opts (pause-gui-menu-options self))
	(define selected (pause-gui-selected-option self))
	(define opening (pause-gui-opening self))
	(define closing (pause-gui-closing self))
	(define progress
	  (cond
	   [(> opening 0)
		(- 1 (/ opening menu-animate-dur))]
	   [(> closing 0)
	    (- 1 (/ closing menu-animate-dur))]
	   [else 1]))
	(define alpha (eround (lerp 0 255 progress)))
	(define title
	  (case type
		[(normal) "Taking A Break..."]
		[(gameclear) "All Clear!!"]
		[(gameover) "Game Over..."]
		[(replay) "Replay Paused"]
		[(replaydone) "Playback Complete"]))
	(define-values (twidth _)
	  (raylib:measure-text-ex
	   (fontbundle-bubblegum32 fonts)
	   title 32.0 0.0))
	(raylib:draw-rectangle-rec
	 0.0 0.0 640.0 480.0 (override-alpha #x60606000 (eround (lerp 0 160 progress))))
	(raylib:draw-text-ex
	 (fontbundle-bubblegum32 fonts)
	 title
	 (+ (fl/ twidth -2.0) playfield-render-offset-x)
	 (lerp 120.0 150.0 progress)
	 32.0 0.0 (override-alpha selected-base-color alpha))
	(render-ingame-menu (fontbundle-bubblegum20 fonts)
						opts selected
						(lerp 80.0 100.0 progress)
						200 20 20.0 alpha))
  (define restart-opt
	(make-menu-item
	 (let ([label (string-append "Restart ("
								 (key-name (assqdr
											(vkey quick-restart)
											(assqdr 'keybindings config)))
								 ")")])
	   (thunk label))
	 (λ (gui)
	  (pause-gui-close-fn-set! gui (thunk (restart gui)))
	  (pause-gui-closing-set! gui 1))))
  (define quick-quit-key
	(format " (~a)" (key-name (assqdr
							   (vkey quick-quit)
							   (assqdr 'keybindings config)))))
  (define quit-opt
	(make-menu-item
	 (let ([label (string-append "Save and Quit" quick-quit-key)])
	   (thunk label))
	 (λ (gui)
	   (if (cheats-on?)
		   (raylib:play-sound (sebundle-invalid sounds))
		   (begin
			 (pause-gui-close-fn-set! gui (thunk (quit gui #t)))
			 (pause-gui-closing-set! gui 1))))))
  (define quit-nosave-opt
	(make-menu-item
	 (let ([label (case type
					[(normal gameclear gameover) "Quit to Menu"]
					[(replay replaydone)
					 (string-append "Quit to Menu" quick-quit-key)])])
	   (thunk label))
	 (λ (gui)
	   (pause-gui-close-fn-set! gui (thunk (quit gui #f)))
	   (pause-gui-closing-set! gui 1))))
  (define resume-opt
	(make-menu-item
	 (thunk "Resume")
	 (λ (gui)
	   (pause-gui-close-fn-set! gui (thunk (unpause gui)))
	   (pause-gui-closing-set! gui 1))))
  (make-pause-gui
   pause-gui-handle-input pause-gui-tick pause-gui-render
   (case type
	 [(normal)
	  (vector resume-opt quit-opt quit-nosave-opt restart-opt)]
	 [(gameclear gameover)
	  (vector quit-opt quit-nosave-opt restart-opt)]
	 [(replay)
	  (vector resume-opt quit-nosave-opt restart-opt)]
	 [(replaydone)
	  (vector quit-nosave-opt restart-opt)])
   0 menu-animate-dur 0 #f))

(define (truncate-to-whole-spline v)
  (let*-values ([(quot rem) (div-and-mod (sub1 (vlen v)) 3)])
	(if (fxzero? rem)
		;; can directly pass
		v
		;; need to truncate it to the nearest complete segment
		(vector-truncate v (add1 (* 3 quot))))))

(define (facing-point sx sy tx ty)
  (flatan (fl- ty sy) (fl- tx sx)))

(define (facing-player x y)
  (facing-point x y player-x player-y))

(define (dist-away cx cy facing dist)
  (values (fl+ cx (fl* dist (flcos facing)))
		  (fl+ cy (fl* dist (flsin facing)))))

(define (enm-set-dist-away enm cx cy facing dist)
  (define-values (x y)
	(dist-away cx cy facing dist))
  (enm-x-set! enm x)
  (enm-y-set! enm y))

(define (player-invincible?)
  (or (fxpositive? iframes)
	  (stage-ctx-dialogue current-stage-ctx)))

(define (paused?)
  (memp pause-gui? gui-stack))

(define (spawn-drops-with-autocollect drops x y)
  (define ents (spawn-drops drops x y))
  (spawn-task "delayed autocollect"
	(λ (task)
	  (wait 45)
	  (for-each (λ (e) (miscent-addflags e (miscentflags autocollect))) ents))
	(constantly #t)))

(define (draw-bomb)
  (raylib:draw-rectangle-gradient-h
   (fx+ playfield-render-offset-x (fx- (eround bomb-sweep-x-left) 290))
   (fx+ playfield-render-offset-y playfield-min-y)
   290
   playfield-height
   #x8a2be200
   #x8a2be2be)
  (raylib:draw-rectangle-gradient-v
   (fx+ playfield-render-offset-x playfield-min-x)
   (fx+ playfield-render-offset-y (fx- (eround bomb-sweep-y-up) 365))
   playfield-width
   365
   #xdc143c00
   #xdc143cbe)
  (raylib:draw-rectangle-gradient-h
   (fx+ playfield-render-offset-x (eround bomb-sweep-x-right))
   (fx+ playfield-render-offset-y playfield-min-y)
   290
   playfield-height
   #x8a2be2be
   #x8a2be200)
  (raylib:draw-rectangle-gradient-v
   (fx+ playfield-render-offset-x playfield-min-x)
   (fx+ playfield-render-offset-y (eround bomb-sweep-y-down))
   playfield-width
   365
   #xdc143cbe
   #xdc143c00))

(define-record-type fan-builder
  (fields
   (mutable rows)
   (mutable row-width)
   (mutable min-speed)
   (mutable max-speed)
   (mutable global-angle)
   (mutable local-angle)
   (mutable aimed-at-player)
   (mutable offset)
   (mutable render-priority))
  (sealed #t))
(define (fb)
  (make-fan-builder 0 0 0.0 0.0 0.0 0.0 #t 0.0 0))
(define (fbabsolute-aim fb)
  (fan-builder-aimed-at-player-set! fb #f)
  fb)
;; NB: Only works when used with fbshootenm/ez
(define (fboffset fb offset)
  (fan-builder-offset-set! fb offset)
  fb)
(define (fbrenderprio fb priority)
  (fan-builder-render-priority-set! fb priority)
  fb)
(define fbcount
  (case-lambda
	[(fb row-width)
	 (fbcount fb row-width 1)]
	[(fb row-width rows)
	 (fan-builder-rows-set! fb rows)
	 (fan-builder-row-width-set! fb row-width)
	 fb]))
(define fbspeed
  (case-lambda
	[(fb speed)
	 (fbspeed fb speed speed)]
	[(fb min max)
	 (fan-builder-min-speed-set! fb min)
	 (fan-builder-max-speed-set! fb max)
	 fb]))
(define fbang
  (case-lambda
	[(fb global)
	 (fan-builder-global-angle-set! fb (torad global))
	 fb]
	[(fb global local)
	 (fan-builder-global-angle-set! fb (torad global))
	 (fan-builder-local-angle-set! fb (torad local))
	 fb]))
(define (fbshoot fb x y consume)
  (define rows (fan-builder-rows fb))
  (define row-width (fan-builder-row-width fb))
  (define min-speed (fan-builder-min-speed fb))
  (define max-speed (fan-builder-max-speed fb))
  (define base-angle
	(if (fan-builder-aimed-at-player fb)
		(+ (fan-builder-global-angle fb)
		   (facing-player x y))
		(fan-builder-global-angle fb)))
  (define local-angle (fan-builder-local-angle fb))
  (define starting-angle-offset
	(if (odd? row-width)
		(- (* (quotient row-width 2)
			  local-angle))
		(- (+ (/ local-angle 2.0)
			  (* (sub1 (/ row-width 2))
				 local-angle)))))
  (do [(row 0 (add1 row))] [(>= row rows)]
	(let ([speed (lerp min-speed max-speed (/ row rows))])
	  (do [(col 0 (add1 col))] [(>= col row-width)]
		(consume row col speed
 				 (+ base-angle starting-angle-offset
					(* col local-angle)))))))

; TODO: Clean this up? Import a sequence library?
(define (fbcollect fb x y)
  (define result '())
  (fbshoot fb x y
		   (λ args (set! result (cons args result))))
  (reverse! result))

;; helper for the common case of shooting a fanbuilder from the enemy position
;; if provided, bullet control function should take facing, speed, task, bullet
(define fbshootenm
  (case-lambda
	[(fb enm type delay sound)
	 (fbshootenm fb enm type delay sound linear-step-forever)]
	[(fb enm type delay sound control-function)
	 (fbshootez fb type (ex enm) (ey enm) delay sound control-function)]))

(define fbshootez
  (case-lambda
	[(fb type x y delay sound)
	 (fbshootez fb type x y delay sound linear-step-forever)]
	[(fb type x y delay sound control-function)
	 (define offset (fan-builder-offset fb))
	 (define prio (fan-builder-render-priority fb))
	 (fbshoot fb x y
	   (λ (row col speed facing)
		 (when sound
		   (raylib:play-sound sound))
		 (-> (spawn-bullet
			  type
			  (fl+ x (fl* offset (flcos facing)))
			  (fl+ y (fl* offset (flsin facing)))
			  delay (curry control-function facing speed) prio)
			 (bullet-facing-set! facing))))]))

(define-record-type circle-builder
  (fields
   (mutable layers)
   (mutable bullets-per-layer)
   (mutable min-speed)
   (mutable max-speed)
   (mutable global-angle)
   (mutable per-layer-angle)
   (mutable offset)
   (mutable aimed-at-player)
   (mutable render-priority))
  (sealed #t))
(define (cb)
  (make-circle-builder 0 0 0.0 0.0 0.0 0.0 0.0 #t 0))

;; NB: Only works when used with cbshootenm/ez
(define (cboffset cb offset)
  (circle-builder-offset-set! cb offset)
  cb)
(define (cbrenderprio cb priority)
  (circle-builder-render-priority-set! cb priority)
  cb)

(define cbcount
  (case-lambda
	[(cb per-layer)
	 (cbcount cb per-layer 1)]
	[(cb per-layer layers)
	 (circle-builder-layers-set! cb layers)
	 (circle-builder-bullets-per-layer-set! cb per-layer)
	 cb]))
(define (cbabsolute-aim cb)
  (circle-builder-aimed-at-player-set! cb #f)
  cb)
;; If min-speed < max-speed, the layers are fired from inside to outside.
;; Otherwise, the layers are fired from outside to inside
(define cbspeed
  (case-lambda
	[(cb speed)
	 (cbspeed cb speed speed)]
	[(cb min-speed max-speed)
	 (circle-builder-min-speed-set! cb min-speed)
	 (circle-builder-max-speed-set! cb max-speed)
	 cb]))
(define cbang
  (case-lambda
	[(cb global)
	 (circle-builder-global-angle-set! cb (torad global))
	 cb]
	[(cb global per-layer)
	 (circle-builder-global-angle-set! cb (torad global))
	 (circle-builder-per-layer-angle-set! cb (torad per-layer))
	 cb]))
(define (cbshoot cb x y consume)
  (define layers (circle-builder-layers cb))
  (define per-layer (circle-builder-bullets-per-layer cb))
  (define min-speed (circle-builder-min-speed cb))
  (define max-speed (circle-builder-max-speed cb))
  (define per-layer-angle (circle-builder-per-layer-angle cb))
  (define initial-angle
	(if (circle-builder-aimed-at-player cb)
		(+ (circle-builder-global-angle cb)
		   (facing-player x y))
		(circle-builder-global-angle cb)))
  (define per-bullet-angle (/ tau per-layer))
  (do [(layer 0 (add1 layer))] [(>= layer layers)]
	(let ([speed (lerp min-speed max-speed (/ layer layers))]
		  [layer-angle (+ initial-angle (* layer per-layer-angle))])
	  (do [(in-layer 0 (add1 in-layer))] [(>= in-layer per-layer)]
		(consume layer in-layer speed
				 (+ layer-angle (* in-layer per-bullet-angle)))))))

(define (cbcollect cb x y)
  (define result '())
  (cbshoot cb x y (λ args (set! result (cons args result))))
  (reverse! result))

;; helper for the common case of shooting a circlebuilder from the enemy position
;; with a fixed type and linear bullet motion
;; if provided, bullet control function should take facing, speed, task, bullet
(define cbshootenm
  (case-lambda
	[(cb enm type delay sound)
	 (cbshootenm cb enm type delay sound linear-step-forever)]
	[(cb enm type delay sound control-function)
	 (cbshootez cb type (ex enm) (ey enm) delay sound control-function)]))

(define cbshootez
  (case-lambda
	[(cb type x y delay sound)
	 (cbshootez cb type x y delay sound linear-step-forever)]
	[(cb type x y delay sound control-function)
	 (define offset (circle-builder-offset cb))
	 (define prio (circle-builder-render-priority cb))
	 (cbshoot cb x y
			  (λ (layer in-layer speed facing)
				(when sound
				  (raylib:play-sound sound))
				(-> (spawn-bullet type
								  (fl+ x (fl* offset (flcos facing)))
								  (fl+ y (fl* offset (flsin facing)))
								  delay (curry control-function facing speed) prio)
					(bullet-facing-set! facing))))]))

(define-record-type line-builder
  (fields
   (mutable angle)
   (mutable count)
   ;; Can be a function of bullet index in the line, or a constant
   ;; TODO: potentially backport this to fan and circle builders?
   (mutable speed)
   (mutable distance)
   (mutable length))
  (sealed #t))

(define (lb)
  (make-line-builder 0.0 0 0.0 0.0 0.0))

(define (lbang lb angle)
  (line-builder-angle-set! lb angle)
  lb)

(define (lbdist lb dist)
  (line-builder-distance-set! lb dist)
  lb)

(define (lblen lb length)
  (line-builder-length-set! lb length)
  lb)

(define (lbcount lb count)
  (line-builder-count-set! lb count)
  lb)

(define (lbspeed lb speed)
  (line-builder-speed-set! lb speed)
  lb)

(define (lbshoot lb x y consume)
  (define ang (torad (line-builder-angle lb)))
  (define count (line-builder-count lb))
  (define speed
	(let ([orig (line-builder-speed lb)])
	  (if (procedure? orig) orig (λ (_) orig))))
  (define length (line-builder-length lb))
  (define-values (offx offy)
	(dist-away x y ang (line-builder-distance lb)))
  (define-values (start-x start-y)
	(dist-away offx offy (fl+ ang hpi) (fl/ length 2.0)))
  (define-values (step-x step-y)
	(let ([step-length (fl/ length (fx2fl (fx1- (line-builder-count lb))))]
		  [step-dir (fl- ang hpi)])
	  (values (fl* step-length (flcos step-dir))
			  (fl* step-length (flsin step-dir)))))
  (do [(i 0 (fx1+ i))
	   (x start-x (fl+ x step-x))
	   (y start-y (fl+ y step-y))]
	  [(fx= i count)]
	(consume i x y (speed i) ang)))

(define lbshootez
  (case-lambda
	[(lb type x y delay sound)
	 (lbshootez lb type x y delay sound linear-step-forever)]
	[(lb type x y delay sound control-function)
	 (lbshoot
	  lb x y
	  (λ (i x y speed facing)
		(when sound
		  (raylib:play-sound sound))
		(-> (spawn-bullet type x y delay (curry control-function facing speed))
			(bullet-facing-set! facing))))]))

(define lbshootenm
  (case-lambda
	[(lb enm type delay sound)
	 (lbshootenm lb enm type delay sound linear-step-forever)]
	[(lb enm type delay sound control-function)
	 (lbshootez lb type (ex enm) (ey enm) delay sound control-function)]))

(define-record-type spell-descriptor
  (fields
   name
   duration
   health
   bonus
   bgid
   drops
   failed-drops)
  (sealed #t))
(define spells
  (let ([std '((bomb-frag . 1) (point . 50))]
		[std-fail '((bomb-frag . 1) (point . 10))]
		[life-frag '((life-frag . 1) (point . 50))]
		[life-frag-fail '((life-frag . 1) (point . 10))])
	(immutable-vector
	 (make-spell-descriptor
	  "Beginner Sign \"My First Spell Card!\"" 1540 -1 1000000 #f
	  '((bomb . 1) (point . 30))
	  '((bomb . 1) (point . 10)))
	 (make-spell-descriptor
	  "Nature Sign \"Butterfly Smelling the Flowers\"" 720 -1 1000000 #f
	  '((life . 1) (point . 50))
	  '((life . 1) (point . 10)))
	 (make-spell-descriptor "Barrage Sign \"Ojamajo Doremi SHOOT!\""
							2700 12000 1000000 'group life-frag life-frag-fail)
	 (make-spell-descriptor "Spring Sign \"Harukaze Cherry Blossoms\""
							3600 13000 1000000 'doremi std std-fail)
	 (make-spell-descriptor "Floral Sign \"Flower Dance\""
							2400 6000 1000000 'hazuki std std-fail)
	 (make-spell-descriptor "Love Sign \"Star Spiral\""
							2400 12000 1000000 'aiko std std-fail)
	 (make-spell-descriptor "Witch Sign \"Fairy Kaleidoscope\""
							4200 25000 3000000 'group life-frag life-frag-fail)
	 (make-spell-descriptor "Gourmet Sign \"Steak Desire Eater\""
							2700 20000 3000000 'doremi std std-fail)
	 (make-spell-descriptor "Paranormal Sign \"Hazuki's Ghostbusting Challenge\""
							3000 9000 3000000 'hazuki life-frag std-fail)
	 (make-spell-descriptor "Athletic Sign \"Aiko's Pinball Penalty Shootout\""
							2400 25000 3000000 'aiko
							'((bomb . 1) (point . 50))
							'((bomb . 1) (point . 10)))
	 (make-spell-descriptor "\"One Flower, One World\""
							3645 -1 5000000 #f life-frag life-frag-fail)
	 (make-spell-descriptor "\"Magical Stage\""
							2400 27000 5000000 'group
							'((point . 100)) '((point . 15))))))

;; need nonstandard reader to read the nongenerative symbol
#!chezscheme
(define-record-type score-entry
  (fields name score unixtime cleared version)
  (sealed #t)
  (nongenerative #{score-entry byl66r2aw4bzvb0i8cr54d58t-4}))
#!r6rs

(define play-data #f)
(define playdata-path "playdata.dat")
(define (load-play-data)
  (guard (e [(i/o-file-does-not-exist-error? e)
			 (save-play-data
			  `((spell-history . ,(vector-map (λ (_) '(0 . 0))
											  spells))
				;; sorted by score descending
				(hiscore . ())
				(play-frames . 0)
				(games-started . 0)
				(games-cleared . 0)))
			 (load-play-data)])
	(with-input-from-file playdata-path
	  read)))
(define (save-play-data data)
  (with-output-to-file "playdata.dat.tmp"
	(thunk (pretty-print data))
	'truncate)
  (move-file "playdata.dat.tmp" playdata-path))

(define spellcircle-context 60)
(define-record-type bossinfo
  (fields
   name
   name-color
   (mutable moved-last-frame)
   (mutable start-move-frame)
   (mutable start-move-x)
   (mutable start-move-y)
   ;; index into spells array of the active spell, -1 if none
   (mutable active-spell-id)
   (mutable active-spell-bonus)
   ;; #t if the player bombed or died on the current attack
   (mutable active-attack-failed)
   (mutable remaining-timer) ;; frames remaining of time on this attack, 0 if none
   ;; total frames for this attack, 0 if none
   (mutable total-timer)
   ;; of the current attack, 0 if none, -1 if survival
   (mutable max-health)
   ;; immutable vector of healthbars representing all current/future attacks
   ;; used only for rendering and rendered left to right
   (mutable healthbars))
  (sealed #t))

(define (bossinfo-elapsed-frames bossinfo)
  (fx- (bossinfo-total-timer bossinfo)
	   (bossinfo-remaining-timer bossinfo)))

(define default-healthbar-start-x (+ playfield-min-render-x 5))
(define default-healthbar-end-x (- playfield-max-render-x 20))
(define-record-type healthbar
  (fields
   ;; how wide the healthbar is at maximum width
   ;; if -1, means "all remaining horizontal space"
   (mutable width)
   ;; how much padding should come after the healthbar before the next one
   (mutable post-padding)
   top-color
   bottom-color)
  (sealed #t))


(define default-drop '((point . 1)))
(define five-point-items '((point . 5)))
(define ten-point '((point . 10)))

(define (calculate-spell-bonus bossinfo)
  (define grace-period 180)
  (define remaining-time (bossinfo-remaining-timer bossinfo))
  (define total-time (bossinfo-total-timer bossinfo))
  (define max-bonus (bossinfo-active-spell-bonus bossinfo))
  (cond
   [(or (bossinfo-active-attack-failed bossinfo)
		(and (= 7 (bossinfo-active-spell-id bossinfo))
			 (< (unbox doremi-sp2-steaks-collected) 3)))
	0]
   [(or (= -1 (bossinfo-max-health bossinfo))
		(fx<= (fx- total-time remaining-time) grace-period))
	max-bonus]
   [else
	(round-score (lerp (eround (/ max-bonus 2)) max-bonus
					   (/ remaining-time (- total-time grace-period))))]))

(define (fail-current-attack)
  (define (fail-each-enm enm)
	(when (and enm (is-boss? enm))
	  (bossinfo-active-attack-failed-set! (enm-extras enm) #t)))
  (vector-for-each fail-each-enm live-enm))

(define (pretick-enemies)
  (define (pretick-one-enm enm)
	(when enm
	  (let ([damaged-recently (enm-damaged-recently enm)])
		(when (fxpositive? damaged-recently)
		  (enm-damaged-recently-set! enm (fx1- damaged-recently))))
	  (enm-ox-set! enm (ex enm))
	  (enm-oy-set! enm (ey enm))))
  (vector-for-each pretick-one-enm live-enm))

(define (posttick-enemies)
  (define (posttick-one-enm enm)
	(when enm
	  (let ([bossinfo (and (is-boss? enm) (enm-extras enm))])
		(when bossinfo
		  (let ([timer (bossinfo-remaining-timer bossinfo)])
			(unless (fxzero? timer)
			  (bossinfo-remaining-timer-set! bossinfo (fx1- timer))
			  (when (and (fx<= timer 600)
						 (fxzero? (fxmod timer 60)))
				(if (fx<= timer 300)
					(raylib:play-sound (sebundle-timeoutwarn sounds))
					(raylib:play-sound (sebundle-timeout sounds)))))))
		(when (positive? (enm-superarmor enm))
		  (enm-superarmor-set! enm (sub1 (enm-superarmor enm))))
		(let* ([ox (enm-ox enm)] [oy (enm-oy enm)]
			   [x (ex enm)] [y (ey enm)]
			   [stationary-x (epsilon-equal ox x)]
			   [stationary-y (epsilon-equal oy y)]
			   [dx (enm-dx-render enm)]
			   [record-start-move
				(thunk
				 (when bossinfo
				   (when (and (not (bossinfo-moved-last-frame bossinfo))
							  ;; prevent the circle jumping around if the boss starts
							  ;; moving again within spellcircle-context time
							  ;; doing this makes the circle not be lazy for that motion
							  ;; (sticking directly to the boss because the t value
							  ;; computed for the lerp becomes greater than the context)
							  ;; but that's better than having it jump around.
							  ;; TODO: maybe improve this
							  (>= (- frames (bossinfo-start-move-frame bossinfo))
								  spellcircle-context))
					 (bossinfo-start-move-frame-set! bossinfo frames)
					 (bossinfo-start-move-x-set! bossinfo x)
					 (bossinfo-start-move-y-set! bossinfo y))
				   (bossinfo-moved-last-frame-set! bossinfo #t)))])
		  (cond
		   ;; Didn't move: don't update dx-render at all
		   [(and stationary-x stationary-y)
			(when bossinfo
			  (bossinfo-moved-last-frame-set! bossinfo #f))]
		   ;; Stationary on x (moving on y): Go back towards zero
		   ;; TODO: Do we really want this?
		   [stationary-x
			(record-start-move)
			(cond
			 [(flnegative? dx) (enm-dx-render-set!
								enm (flmin 0.0 (fl+ dx (flabs (fl- y oy)))))]
			 [(flpositive? dx) (enm-dx-render-set!
								enm (flmax 0.0 (fl- dx (flabs (fl- y oy)))))])]
		   ;; Moving on x: Go in the direction we're moving (up to a cap)
		   [else
			(record-start-move)
			(enm-dx-render-set! enm (clamp (fl+ dx (fl- x ox)) -10.0 10.0))])))))
  (vector-for-each posttick-one-enm live-enm))

;; TODO put the optional args in an alist or something?
(define spawn-enemy
  (case-lambda
	[(type x y health control-function)
	 (spawn-enemy type x y health control-function default-drop)]
	[(type x y health control-function drops)
	 (spawn-enemy type x y health control-function drops #f)]
	[(type x y health control-function drops on-death)
	 (let ([idx (vector-index #f live-enm)])
	   (unless idx
		 (error 'spawn-enemy "No more open enemy slots!"))
	   (let ([enemy (make-enm type x y x y health health frames #f
							  0 empty-enmflags
							  drops on-death 0 0.0 #f)])
		 (vector-set! live-enm idx enemy)
		 (spawn-task
		  (symbol->string type)
		  (λ (task) (control-function task enemy))
		  (thunk (eq? enemy (vnth live-enm idx))))
		 enemy))]))

(define (delete-enemy enm)
  (let ([idx (vector-index enm live-enm)])
	(when idx
	  (vector-set! live-enm idx #f))))

(define (enemy-death-effects enm)
  (raylib:play-sound (sebundle-enmdie sounds))
  (spawn-particle
   (particletype enmdeath)
   (fl+ (ex enm) (centered-roll visual-rng 20.0))
   (fl+ (ey enm) (centered-roll visual-rng 20.0))
   30 '((start-radius . 2)
		(end-radius . 85))))

(define kill-enemy
  (case-lambda
	[(enm)
	 (kill-enemy enm #f)]
	;; force-standard-logic is useful for ending spells and such,
    ;; where you don't want to be spawning revenge bullets
	[(enm force-standard-logic)
	 (when (fxpositive? (enm-health enm))
	   (enm-health-set! enm 0))
	 (let ([do-standard-logic (or force-standard-logic
								  (not (enm-on-death enm))
								  ((enm-on-death enm) enm))])
	   (when do-standard-logic
		 (spawn-enm-drops enm)
		 (enemy-death-effects enm)
		 (delete-enemy enm)))]))

(define damage-enemy
  (case-lambda
	[(enm amount)
	 (damage-enemy enm amount #t #f)]
	[(enm amount playsound)
	 (damage-enemy enm amount playsound #f)]
	[(enm amount playsound ignore-armor)
	 (set! current-score (+ current-score 20))
	 (if (enm-invincible? enm)
		 (when playsound
		   (raylib:play-sound (sebundle-damageresist sounds)))
		 (let* ([superarmor (and
							 (not ignore-armor)
							 (or (positive? (enm-superarmor enm))
								 (let ([o (enm-redirect-damage enm)])
								   (and o (positive? (enm-superarmor o))))))]
				[amount (cond
						 [superarmor
						  (max 1 (eround (* 0.1 amount)))]
						 [else amount])]
				[target (or (enm-redirect-damage enm)
							enm)])
		   (when (and playsound (positive? amount) (positive? (enm-health target)))
			 (raylib:play-sound
			  (cond
			   [superarmor (sebundle-damageresist sounds)]
			   [(enm-lowhealth target) (sebundle-damage1 sounds)]
			   [else (sebundle-damage0 sounds)])))
		   (when (> amount 0)
			 (enm-damaged-recently-set! enm 20)
			 (enm-health-set! target (- (enm-health target) amount))
			 (when (fx<= (enm-health target) 0)
			   (kill-enemy target)))))]))

(define (spawn-drops drops x y)
  (fold-left
   (λ (acc drop)
	 (define type (car drop))
	 (define count (cdr drop))
	 (let loop ([i 0] [acc acc])
	   (if (fx>= i count)
		   acc
		   ;; skip fuzz on the very first item, so that in the simple case of a single
		   ;; drop, it doesn't awkwardly get spawned away from the enemy
		   (let* ([skip-fuzz (and (fxzero? i)
								  (eq? drop (car drops)))]
				  [fuzz-x (if skip-fuzz 0.0 (- (roll game-rng 100) 50.0))]
				  [fuzz-y (if skip-fuzz 0.0 (- (roll game-rng 30) 15.0))])
			 (let ([ent (spawn-misc-ent
						 type
						 (+ x fuzz-x) (+ y fuzz-y)
						 -3.0 0.08)])
			   (when (fxpositive? bombing)
				 (spawn-task "delayed autocollect"
				   (λ (task)
					 (wait 45)
					 (miscent-addflags ent (miscentflags autocollect)))
				   (constantly #t)))
			   (loop (fx1+ i) (cons ent acc)))))))
   '()
   drops))

(define (spawn-enm-drops enm)
  (if (enm-hasflag? enm (enmflag autocollect))
	  (spawn-drops-with-autocollect (enm-drops enm) (ex enm) (ey enm))
	  (spawn-drops (enm-drops enm) (ex enm) (ey enm))))

(define (damage-player)
  ;; if player is already dying, don't reset this
  (when (and (not (player-invincible?))
			 (fxzero? death-timer))
	(raylib:play-sound (sebundle-playerdie sounds))
	(set! death-timer deathbomb-time)))

(define (kill-player)
  (set! iframes 180)
  (fail-current-attack)
  (stage-ctx-bombed-or-died-set! current-stage-ctx #t)
  (when (and force-invincible
			 (< bomb-stock 3))
	(set! bomb-stock 3))
  (unless force-invincible
	(raylib:play-sound (sebundle-shoot0 sounds))

	(if (< life-stock 1)
		(begin
		  (play-music (musbundle-lupinasu-no-komoriuta-piano music))
		  (replace-gui (mk-pause-gui
						(if (is-liveplay)
							(pausetype gameover)
							(pausetype replaydone)))))
		(begin
		  (when (>= life-stock 1)
			(set! life-stock (sub1 life-stock)))
		  (when (< bomb-stock 3)
			(set! bomb-stock 3))

		  (set! respawning respawning-max)
		  (set! player-x 0.0)
		  (set! player-y initial-player-y)))))

(define (check-laser-collision lx ly rotation lradius length
							   px py pradius)
  ;; the strategy is to invert reference frame so that the laser is at
  ;; position 0, 0 with rotation 0
  ;; Then we just use axis-aligned collision testing
  (let* ([neg-rotation (fl- rotation)]
		 [cos-neg-theta (flcos neg-rotation)]
		 [sin-neg-theta (flsin neg-rotation)]
		 [pxt (fl- px lx)]
		 [pyt (fl- py ly)]
		 [pxr (fl- (fl* pxt cos-neg-theta) (fl* pyt sin-neg-theta))]
		 [pyr (fl+ (fl* pxt sin-neg-theta) (fl* pyt cos-neg-theta))])
	;; now in this reference frame, the laser point is at 0, 0.
	;; its hitbox extends `lradius` above and below and `length` to the right
	(check-collision-circle-rec
	 pxr pyr pradius
	 0.0 (fl- lradius) length (fl* 2.0 lradius))))

(define (check-player-collision bullet player-radius)
  (define is-laser (eq? 'fixed-laser (bullet-family (bullet-type bullet))))
  (if is-laser
	  (check-laser-collision (bx bullet) (by bullet)
							 (bullet-facing bullet)
							 (laser-radius bullet)
							 (laser-length bullet)
							 player-x player-y player-radius)
	  (let ([radius (bullet-hit-radius (bullet-type bullet))])
		(when (positive? radius)
		  (check-collision-circles
		   player-x player-y player-radius
		   (bx bullet) (by bullet)
		   radius)))))

(define (process-collisions)
  (define (collide-one-bullet bullet)
	(when (and bullet (bullet-active? bullet))
	  (let ([is-laser (eq? 'fixed-laser (bullet-family (bullet-type bullet)))])
		(when (and (if is-laser
					   (fx>= (fx- frames (laser-last-grazed-at bullet)) 4)
					   (not (bullet-grazed bullet)))
				   (check-player-collision bullet graze-radius))
		  (set! graze (fx1+ graze))
		  (set! item-value (fx+ 10 item-value))
		  (set! current-score (fx+ 1000 current-score))
		  (if is-laser
			  (laser-last-grazed-at-set! bullet frames)
			  (bullet-grazed-set! bullet #t))
		  (spawn-particle
		   (particletype graze)
		   player-x player-y
		   25
		   (list (cons 'dir
					   ;; 80% of the time, particle flies towards bullet
					   ;; 20% of the time, away from it
					   (torad (fl+ (centered-roll visual-rng 90.0)
								   (if (fl< (bx bullet) player-x)
									   180.0 0.0)
								   (if (fl< (roll visual-rng) 0.2)
									   180.0 0.0))))
				 (cons 'speed (fl+ 1.0 (fl* 2.0 (roll visual-rng))))
				 (cons 'rot (fl* (roll visual-rng) 360.0))))
		  (raylib:play-sound (sebundle-graze sounds)))

		(when (and
			   (not (bullet-hasflag? bullet (bltflag noclip)))
			   (check-player-collision bullet hit-radius))
		  (unless is-laser
			(cancel-bullet bullet))
		  (damage-player)))))
  (define (collide-one-enm enm)
	(when enm
	  (unless (enm-hasflag? enm (enmflag nocollide))
		(let-values ([(x y w h) (enm-collision-box enm)])
		  (when (check-collision-circle-rec
				 player-x player-y hit-radius
				 x y w h)
			(damage-player))))))
  (vector-for-each collide-one-bullet live-bullets)
  (vector-for-each collide-one-enm live-enm))

(define (linear-step-forever facing speed task blt)
  (bullet-facing-set! blt facing)
  (loop-forever (linear-step facing speed blt)))

(define (linear-step facing speed blt)
  (bullet-x-set! blt (fl+ (bx blt) (fl* speed (flcos facing))))
  (bullet-y-set! blt (fl+ (by blt) (fl* speed (flsin facing)))))

(define (linear-step-enm-forever facing speed enm)
  (loop-forever (linear-step-enm facing speed enm)))

(define (linear-step-enm facing speed enm)
  (enm-x-set! enm (fl+ (ex enm) (fl* speed (flcos facing))))
  (enm-y-set! enm (fl+ (ey enm) (fl* speed (flsin facing)))))

(define (linear-step-separate vx vy blt)
  (define ox (bx blt))
  (define oy (by blt))
  (define nx (fl+ ox vx))
  (define ny (fl+ oy vy))
  (bullet-x-set! blt nx)
  (bullet-y-set! blt ny)
  (bullet-facing-set! blt (facing-point ox oy nx ny)))
(define linear-step-gravity-forever
  (case-lambda
	([facing speed ay task blt]
	 (linear-step-gravity-forever facing speed ay +inf.0 task blt))
	([facing speed ay max-vy task blt]
	 (define vx (fl* speed (flcos facing)))
	 (define vy (fl* speed (flsin facing)))
	 (bullet-facing-set! blt facing)
	 (let loop ([vy vy])
	   (linear-step-separate vx vy blt)
	   (yield)
	   (loop (flmin (fl+ vy ay) max-vy))))))

;; Returns once the bullet reaches stationary speed
;; acceleration should be negative
(define (linear-step-decelerate facing speed accel blt)
  (linear-step-decelerate-to facing speed accel 0.0 blt))
(define (linear-step-decelerate-to facing speed accel min-speed blt)
  (bullet-facing-set! blt facing)
  (let loop ([v speed])
	(bullet-x-set! blt (fl+ (bx blt)
							(fl* v (flcos facing))))
	(bullet-y-set! blt (fl+ (by blt)
							(fl* v (flsin facing))))
	(yield)
	(let ([next-v (fl+ v accel)])
	  (when (fl> next-v min-speed)
		(loop next-v)))))

;; Returns once the bullet reaches max-speed
(define (linear-step-accelerate facing speed accel max-speed blt)
  (bullet-facing-set! blt facing)
  (let loop ([v speed])
	(bullet-x-set! blt (fl+ (bx blt)
							(fl* v (flcos facing))))
	(bullet-y-set! blt (fl+ (by blt)
							(fl* v (flsin facing))))
	(yield)
	(let ([next-v (fl+ v accel)])
	  (when (fl< next-v max-speed)
		(loop next-v)))))
;; Maintains max-speed once it's reached
(define (linear-step-accelerate-forever facing speed accel max-speed task blt)
  (linear-step-accelerate facing speed accel max-speed blt)
  (linear-step-forever facing max-speed task blt))

(define (linear-step-with-bounce facing speed task blt)
  (let loop ()
	(let ([ox (bx blt)]
		  [oy (by blt)])
	  (linear-step facing speed blt)
	  (yield)
	  (let ([nx (bx blt)]
			[ny (by blt)])
		(cond
		 [(> ny playfield-max-y)
		  (linear-step-forever facing speed task blt)]
		 [(< ny playfield-min-y)
		  (let ([xv (flcos facing)]
				[yv (flsin facing)])
			(linear-step-forever (flatan (fl- yv) xv) speed task blt))]
		 [(or (< nx playfield-min-x)
			  (> nx playfield-max-x))
		  (let ([xv (flcos facing)]
				[yv (flsin facing)])
			(linear-step-forever (flatan yv (fl- xv)) speed task blt))]))
	  (loop))))

(define (linear-step-curve facing init-speed accel angvel max-dfacing task blt)
  (let loop ([ang facing]
			 [speed init-speed])
	(linear-step ang speed blt)
	(bullet-facing-set! blt ang)
	(yield)
	(let ([next-ang (fl+ ang angvel)])
	  (if (fl<= (flabs (fl- next-ang facing)) max-dfacing)
		  (loop next-ang (fl+ speed accel))
		  ang))))

(define-record-type particle
  (fields
   type
   (mutable x)
   (mutable y)
   max-age
   (mutable age)
   extra-data)
  (sealed #t))

;; todo: consider moving this into stage-ctx if we don't end up adding effects
;; to the menus
(define live-particles (make-vector 2048 #f))

(define (spawn-particle type x y max-age extra)
  (let ([idx (vector-index #f live-particles)])
	(let ([p (make-particle type x y max-age 0 extra)])
	  (when idx
		(vector-set! live-particles idx p))
	  p)))

(define (delete-particle p)
  (let ([idx (vector-index p live-particles)])
	(when idx
	  ;; tolerate killing already-removed/dead
	  (vector-set! live-particles idx #f))))

(define (tick-particles)
  (define (tick-one-particle p)
	(when p
	  (particle-age-set! p (fx1+ (particle-age p)))
	  (particletype-case (particle-type p)
		([graze maple maple-grayscale]
		 (let ([dir (assqdr 'dir (particle-extra-data p))]
			   [speed (assqdr 'speed (particle-extra-data p))])
		   (particle-x-set! p (+ (particle-x p) (* speed (cos dir))))
		   (particle-y-set! p (+ (particle-y p) (* speed (sin dir))))))
		([itemvalue]
		 (particle-y-set! p (- (particle-y p) 0.5))))
	  (when (fx> (particle-age p) (particle-max-age p))
		(delete-particle p))))
  (vector-for-each tick-one-particle live-particles))

(define (draw-centered-field-text fonts age max-age text render-y size color bg)
  (define-values (width height)
	(raylib:measure-text-ex (fontbundle-cabin24 fonts) text size 0.0))
  (define render-x (+ playfield-render-offset-x (/ width -2.0)))
  (define start-fadeout-age (- max-age 30))
  (define alpha
	(cond
	 [(< age 30)
	  (eround (lerp 0 255 (ease-out-cubic (/ age 30))))]
	 [(< age start-fadeout-age) color]
	 [else
	  (eround (lerp 255 0 (/ (- age start-fadeout-age)
							 (- max-age start-fadeout-age))))]))
  (when bg
	(raylib:draw-rectangle-rec
	 (fl- render-x 5.0)
	 (fl- render-y 5.0)
	 (fl+ width 10.0)
	 (fl+ height 10.0)
	 (override-alpha #x888888aa (fxmin alpha #xaa))))
  (raylib:draw-text-ex
   (fontbundle-cabin24 fonts)
   text
   render-x render-y
   size 0.0
   (override-alpha color alpha)))


(define (draw-particles textures fonts)
  (define (draw-one-particle p)
	(when p
	  (let ([age (particle-age p)]
			[max-age (particle-max-age p)]
			[render-x (+ (particle-x p) playfield-render-offset-x)]
			[render-y (+ (particle-y p) playfield-render-offset-y)]
			[extra-data (particle-extra-data p)]
			[type (particle-type p)])
		(particletype-complete-case type
		  ;; this function doesn't draw boss titlecards, which happen in a later pass so
		  ;; they render on top of dialogue portraits. jank but whatever.
		  ([doremi-title hazuki-title aiko-title] (void))
		  ([maple maple-grayscale]
		   (let* ([t (/ age max-age)]
				  [sz (lerp (assqdr 'initsz extra-data) 16.0 t)]
				  [rot (assqdr 'rot extra-data)])
			 (draw-sprite-pro-with-rotation
			  textures type
			  (fl+ rot (flmod (* frames 3.0) 360.0))
			  (make-rectangle render-x render-y sz sz)
			  (override-alpha -1 (eround (lerp 255 0 t))))))
		  ([graze]
		   (let* ([t (/ age max-age)]
				  [sz (lerp 6.0 0.0 t)]
				  [rot (assqdr 'rot (particle-extra-data p))])
			 (raylib:draw-rectangle-pro render-x render-y sz sz
										(fl/ sz 2.0) (fl/ sz 2.0)
										rot #xf5f5f5f5)))
		  ([enmdeath]
		   (let ([t (/ age max-age)])
			 (raylib:draw-circle-lines-v
			  render-x render-y
			  (inexact (lerp (assqdr 'start-radius extra-data)
							 (assqdr 'end-radius extra-data)
							 t))
			  (override-alpha -1 (eround (lerp 255 0 t))))))
		  ([cancel]
		   (let* ([t (/ age max-age)]
				  [alpha (eround (lerp 255 128 (ease-in-quad t)))]
				  [age (quotient age 3)]
				  [v (if (fx< age 4) 0 64)]
				  [u (* 64 (fxmod age 4))])
			 (raylib:draw-texture-pro-fix
			  (txbundle-bulletcancel textures)
			  u v 64 64
			  (make-rectangle (- render-x 24.0) (- render-y 24.0) 48.0 48.0)
			  v2zero 0.0 (override-alpha -1 alpha))))
		  ([itemvalue]
		   (let ([alpha (round (lerp 255 0 (ease-in-quad (/ age max-age))))]
				 [color (car extra-data)]
				 [value (cdr extra-data)]
				 [render-x (fl+ render-x 10.0)])
			 (let-values ([(width _) (raylib:measure-text-ex
									  (fontbundle-cabin16 fonts)
									  value 16.0 0.0)])
			   (raylib:draw-text-ex
				(fontbundle-cabin16 fonts)
				value
				;; display to the left if we wouldn't have room on the right
				;; this is done here instead of when the particle is spawned so that
				;; we don't have to pass the fonts to the game logic
				(if (> (+ render-x width) playfield-max-render-x)
					(- render-x width 20.0)
					render-x)
				render-y
				16.0 0.0 (fxlogior color alpha)))))
		  ([circle-hint circle-hint-opaque]
		   (let* ([color (assqdr 'color extra-data)]
				  [easer (assqdr 'easer extra-data values)]
				  [r (lerp (assqdr 'r1 extra-data)
						   (assqdr 'r2 extra-data)
						   (easer (/ age max-age)))])
			 ((if (eq? type 'circle-hint-opaque)
				  raylib:draw-circle-v
				  raylib:draw-circle-lines-v)
			  render-x render-y
			  r color)))
		  ([warning-line]
		   (let* ([fade-time (assqdr 'fade-time extra-data)]
				  [fade-threshold (- max-age fade-time)]
				  [color (let ([color0 (assqdr 'color extra-data)])
						   (if (> age fade-threshold)
							   (override-alpha
								color0
								(eround
								 (* (fxlogand #xff color0)
									(- 1 (/ (- age fade-threshold) fade-time)))))
							   color0))]
				  [len (lerp
						0.0 (assqdr 'len extra-data)
						(clamp (/ age (assqdr 'extend-time extra-data)) 0.0 1.0))]
				  [facing (assqdr 'facing extra-data)]
				  [ex (fl+ render-x (fl* len (flcos facing)))]
				  [ey (fl+ render-y (fl* len (flsin facing)))])
			 (raylib:draw-line-ex
			  render-x render-y ex ey (assqdr 'thickness extra-data) color)))
		  ([spellbonus clear-bonus]
		   (draw-centered-field-text
			fonts age max-age extra-data render-y 24.0 -1 #f))
		  ([text-hint]
		   (let ([text (assqdr 'text extra-data)]
				 [size (assqdr 'size extra-data)]
				 [color (assqdr 'color extra-data)])
			 (draw-centered-field-text
			  fonts age max-age text render-y size color #t)))
		  ([stage-title]
		   (let* ([outtime (- max-age 60)]
				  [t (cond
					  [(< age 60) (/ age 60)]
					  [(>= age outtime) (- 1 (/ (- age outtime) 60))]
					  [else 1.0])]
				  [dy (lerp -20.0 0.0 t)]
				  [alpha (eround (* 255 t))])
			 (raylib:draw-texture-pro-fix
			  (txbundle-titlecard textures)
			  0 0 1353 102
			  (make-rectangle 53.875 (fl+ 80.0 dy) 338.25 25.5)
			  v2zero 0.0 (fxior #xffffff00 alpha))))
		  ([stage-blurb]
		   (let* ([outtime (- max-age 60)]
				  [t (cond
					  [(< age 60) (/ age 60)]
					  [(>= age outtime) (- 1 (/ (- age outtime) 60))]
					  [else 1.0])]
				  [dx (lerp -20.0 0.0 t)]
				  [color (fxior #xf0f0f000 (eround (* 255 t)))])
			 (raylib:draw-text-ex
			  (fontbundle-bubblegum20 fonts)
			  "All together, let's sing out"
			  (fl+ 100.0 dx) 196.0
			  20.0 0.0 color)
			 (raylib:draw-text-ex
			  (fontbundle-bubblegum20 fonts)
			  "Pirika Pirilala--"
			  (fl+ 120.0 dx) 223.0
			  20.0 0.0 color)
			 (raylib:draw-text-ex
			  (fontbundle-bubblegum20 fonts)
			  "Let us sing, let us dance, and let us dodge a lot!"
			  (fl+ 140.0 dx) 250.0
			  20.0 0.0 color)))))))
  (vector-for-each draw-one-particle live-particles))

(define (draw-boss-titlecards textures fonts)
  (vector-for-each
   (λ (p)
	 (when (and p (memq (particle-type p) '(doremi-title hazuki-title aiko-title)))
	   (let*-values
		   ([(age) (particle-age p)]
			[(max-age) (particle-max-age p)]
			[(render-x) (+ (particle-x p) playfield-render-offset-x)]
			[(render-y) (+ (particle-y p) playfield-render-offset-y)]
			[(type) (particle-type p)]
			[(title-text boss-name name-color flower-sprite)
			 (case type
			   ([doremi-title]
				(values "World's Most Unfortunate Pretty Girl"
						"Harukaze Doremi"
						doremi-color 'flower-red))
			   ([hazuki-title]
				(values "Elegant and Perfect Lady" "Fujiwara Hazuki"
						hazuki-color 'flower-orange))
			   ([aiko-title]
				(values "Straightforward Osakan Girl" "Senoo Aiko"
						aiko-color 'flower-blue)))]
			[(twidth theight)
			 (raylib:measure-text-ex (fontbundle-bubblegum16 fonts)
									 title-text 16.0 0.0)]
			[(nwidth nheight)
			 (raylib:measure-text-ex (fontbundle-bubblegum20 fonts)
									 boss-name 20.0 0.0)]
			[(animation-multiplier)
			 (cond
			  [(<= age 45)
			   (inexact (/ age 45))]
			  [(>= age (- max-age 45))
			   (fl- 1.0 (inexact (/ (- age (- max-age 45)) 45)))]
			  [else 1.0])]
			[(alpha) (fl* animation-multiplier 255.0)])
		 (raylib:draw-rectangle-rounded
		  ;; name assumed to be narrower than title
		  (fl+ (fl- render-x (fl/ twidth 2.0) 10.0)
			   (lerp -20.0 0.0 animation-multiplier))
		  render-y
		  (fl+ 10.0 twidth 10.0) (fl+ 10.0 theight 5.0 nheight 10.0)
		  0.25 0
		  (fxlogior #x93939300 (eround (fl* alpha 0.628))))
		 (draw-sprite-with-scale-rotation
		  textures flower-sprite
		  (fl* (ease-in-out-quad animation-multiplier) 180.0) 0.75
		  (fl+ (fl- render-x (fl/ twidth 2.0) 10.0)
			   (lerp -35.0 0.0 animation-multiplier))
		  render-y
		  (override-alpha -1 (eround alpha)))
		 (raylib:draw-text-ex
		  (fontbundle-bubblegum16 fonts) title-text
		  (fl- render-x (fl/ twidth 2.0))
		  (fl+ render-y 10.0 (lerp -20.0 0.0 animation-multiplier))
		  16.0 0.0
		  (override-alpha -1 (eround alpha)))
		 (raylib:draw-text-ex
		  (fontbundle-bubblegum20 fonts) boss-name
		  (fl- render-x (fl/ nwidth 2.0))
		  (fl+ render-y 10.0 theight 5.0 (lerp -20.0 0.0 animation-multiplier))
		  20.0 0.0
		  (override-alpha name-color (eround alpha))))))
   live-particles))

(define-record-type miscent
  (fields
   type
   (mutable x)
   (mutable y)
   (mutable vy)
   (mutable ay)
   (mutable livetime)
   (mutable flags))
  (sealed #t))

(define (miscent-hasflag? ent flag)
  (enum-set-member? flag (miscent-flags ent)))

(define (miscent-addflags ent flags)
  (miscent-flags-set! ent (enum-set-union (miscent-flags ent) flags))
  ent)

(define (miscent-clrflags ent flags)
  (miscent-flags-set! ent (enum-set-difference (miscent-flags ent) flags))
  ent)

(define (miscent-supports-autocollect? ent)
  (not (memq (miscent-type ent) '(mainshot steak))))

(define (autocollect-all-items)
  (vector-for-each
   (λ (ent)
	 (when (and ent (miscent-supports-autocollect? ent))
	   (miscent-addflags ent (miscentflags autocollect))))
   live-misc-ents))

(define (spawn-misc-ent type x y vy ay)
  (let ([idx (vector-index #f live-misc-ents)])
	(unless idx
	  (error 'spawn-misc-ent "No more open misc entity slots!"))
	(let ([ent (make-miscent type x y vy ay 0 empty-miscentflags)])
	  (vector-set! live-misc-ents idx ent)
	  (case type
		[(bomb bomb-frag)
		 (raylib:play-sound (sebundle-dropbomb sounds))]
		[(life life-frag)
		 (raylib:play-sound (sebundle-droplife sounds))])
	  ent)))

(define (delete-misc-ent ent)
  (let ([idx (vector-index ent live-misc-ents)])
	(when idx
	  ;; tolerate killing already-removed/dead
	  (vector-set! live-misc-ents idx #f))))

(define (add-bombs amt)
  (define old-stock bomb-stock)
  (define limit 5)
  (define new-stock (+ bomb-stock amt))
  (define amt-over-limit (- new-stock limit))
  (if (positive? amt-over-limit)
	  (let ()
		(set! bomb-stock limit)
		;; nb: must be divisible by 3
		(set! item-value (+ item-value (* 6000 amt-over-limit))))
	  (set! bomb-stock new-stock))
  (if (not (= (floor old-stock) (floor bomb-stock)))
	  (raylib:play-sound (sebundle-spellcapture sounds))
	  (raylib:play-sound (sebundle-item sounds))))

(define (add-lives amt)
  (define old-stock life-stock)
  (define limit 8)
  (define new-stock (+ life-stock amt))
  (define amt-over-limit (- new-stock limit))
  (if (positive? amt-over-limit)
	  (let ()
		(set! life-stock limit)
		(add-bombs amt-over-limit))
	  (set! life-stock new-stock))
  (if (not (= (floor old-stock) (floor life-stock)))
	  (raylib:play-sound (sebundle-extend sounds))
	  (raylib:play-sound (sebundle-item sounds))))

(define (tick-misc-ents)
  (define (tick-one-miscent ent)
	(when ent
	  (let* ([type (miscent-type ent)]
			 [terminal-velocity
			  (case type
				([point life-frag big-piv life bomb-frag small-piv bomb] 8.0)
				(else +inf.0))]
			 [do-standard-movement
			  (thunk
			   (let ([vy (miscent-vy ent)]
					 [ay (miscent-ay ent)])
				 (when (not (zero? vy))
	  			   (miscent-y-set! ent (+ (miscent-y ent) vy)))
				 (when (and (not (zero? ay)) (< vy terminal-velocity))
				   (miscent-vy-set! ent (+ vy ay)))))])
		(miscenttype-case type
		  ([mainshot]
		   (do-standard-movement)
		   (call/1cc
			(λ (return)
			  (vector-for-each
			   (λ (enm)
				 (when enm
				   (let-values ([(ehx ehy ehw ehh) (enm-hurtbox enm)])
					 (when (and
							(not (enm-invincible? enm))
							(check-collision-recs
							 ehx ehy ehw ehh
							 (- (miscent-x ent) 6)
							 (- (miscent-y ent) 10)
							 12 16))
					   (delete-misc-ent ent)
					   (damage-enemy enm 25)
					   (return)))))
			   live-enm)
			  (when (< (miscent-y ent) playfield-min-y)
				(delete-misc-ent ent)))))
		  ([needle]
		   (do-standard-movement)
		   (call/1cc
			(λ (return)
			  (vector-for-each
			   (λ (enm)
				 (when enm
				   (let-values ([(ehx ehy ehw ehh) (enm-hurtbox enm)])
					 (when (and
							(not (enm-invincible? enm))
							(check-collision-recs
							 ehx ehy ehw ehh
							 (- (miscent-x ent) 5)
							 (- (miscent-y ent) 6)
							 10 52))
					   (delete-misc-ent ent)
					   (damage-enemy enm 10)
					   (return)))))
			   live-enm)
			  ;; extra fuzz for length
			  (when (< (miscent-y ent) (- playfield-min-y 50))
				(delete-misc-ent ent)))))
		  ([point life-frag big-piv life bomb-frag small-piv bomb]
		   (when (stage-ctx-dialogue current-stage-ctx)
			 (miscent-addflags ent (miscentflags autocollect)))
		   (cond
			[(miscent-hasflag? ent (miscentflag autocollect))
			 ;; todo dedupe with below
			 ;; todo acceleration?
			 (let ([dir-to-player (v2unit (vec2 (- player-x (miscent-x ent))
												(- player-y (miscent-y ent))))])
			   (miscent-x-set! ent (+ (miscent-x ent) (* (v2x dir-to-player) 8)))
			   (miscent-y-set! ent (+ (miscent-y ent) (* (v2y dir-to-player) 8))))]
			[(and
			  (not (eq? type 'small-piv)) (not (eq? type 'big-piv))
			  (check-collision-circle-rec
			   player-x player-y (if focused-immediate vacuum-radius-focused
									 vacuum-radius-unfocused)
			   (- (miscent-x ent) 8) (- (miscent-y ent) 8)
			   16 16))
			 (let ([dir-to-player (v2unit (vec2 (- player-x (miscent-x ent))
												(- player-y (miscent-y ent))))])
			   (miscent-x-set! ent (+ (miscent-x ent) (* (v2x dir-to-player) 6)))
			   (miscent-y-set! ent (+ (miscent-y ent) (* (v2y dir-to-player) 6)))
			   ;; reset this to something reasonable
			   (miscent-vy-set! ent 1.0))]
			[else (do-standard-movement)])
		   (when (check-collision-circle-rec
				  player-x player-y hit-radius
				  (- (miscent-x ent) 8) (- (miscent-y ent) 8)
				  16 16)
			 (case type
			   ([point]
				(raylib:play-sound (sebundle-item sounds))
				(let* ([value-multiplier
						(if (or (miscent-hasflag? ent (miscentflag autocollect))
								(< player-y poc-y))
							1.0
							(max 0.25
								 (- 1.0 (/ (- player-y poc-y)
										   (- playfield-max-y poc-y)))))]
					   [value (round-score (* item-value value-multiplier))])
				  (set! current-score (+ current-score value))
				  (spawn-particle
				   (particletype itemvalue)
				   (miscent-x ent) (- (miscent-y ent) 10.0)
				   60 (cons (if (= 1 value-multiplier)
								#xffd70000
								#xf5f5f500)
							(number->string value)))))
			   ([life-frag] (add-lives 1/3))
			   ([life] (add-lives 1))
			   ([bomb-frag] (add-bombs 1/3))
			   ([bomb] (add-bombs 1))
			   ([small-piv]
				(raylib:play-sound (sebundle-item sounds))
				(set! item-value (+ 50 item-value))
				(set! current-score (+ 100 current-score)))
			   ([big-piv]
				(raylib:play-sound (sebundle-item sounds))
				(set! item-value (+ 1000 item-value))
				(set! current-score (+ 1000 current-score))))
			 (delete-misc-ent ent))
		   (when (> (miscent-y ent) (+ playfield-max-y 20))
			 (delete-misc-ent ent))))
		(miscent-livetime-set! ent (add1 (miscent-livetime ent))))))
  (vector-for-each tick-one-miscent live-misc-ents))

(define (miscent-should-spin? ent)
  (define set (make-miscent-type-set point life life-frag bomb bomb-frag))
  (enum-set-member? (miscent-type ent) set))

(define (draw-misc-ents-except-steak textures)
  (define (draw-one-miscent draw-type ent)
	(define type (and ent (miscent-type ent)))
	(when (eq? type draw-type)
	  (let ([render-x (+ playfield-render-offset-x (miscent-x ent))]
			[render-y (+ playfield-render-offset-y (miscent-y ent))])
		(miscenttype-case type
		  ([mainshot]
		   (draw-sprite-with-rotation
			textures 'mainshot -90.0
			render-x render-y #xffffffdd)
		   (when show-hitboxes
			 (raylib:draw-rectangle-rec
			  (fl- render-x 6.0) (fl- render-y 10.0) 12.0 16.0
			  red)
			 (raylib:draw-circle-v render-x render-y 2.0 green)))
		  ([needle]
		   ;; todo: different rendering when it hits something?
		   (draw-sprite-with-rotation
			textures 'needle -90.0
			render-x render-y #xffffffdd)
		   (when show-hitboxes
			 (raylib:draw-rectangle-rec
			  (fl- render-x 5.0) (fl- render-y 6.0) 10.0 52.0
			  red)
			 (raylib:draw-circle-v render-x render-y 2.0 green)))
		  ([point life-frag big-piv life bomb-frag small-piv bomb]
		   (let ([livetime (miscent-livetime ent)])
			 (if (and (fx<= livetime 24) (miscent-should-spin? ent))
				 (draw-sprite-with-rotation
				  textures type (fx2fl (* 45 (quotient livetime 3)))
				  render-x render-y -1)
				 (draw-sprite textures type render-x render-y
							  (if (memq type '(big-piv small-piv)) #xffffffc0 -1))))
		   (when show-hitboxes
			 (raylib:draw-rectangle-rec
			  (fl- render-x 8.0) (fl- render-y 8.0) 16.0 16.0
			  red)))))))
  (for-each
   (λ (type)
	 (vector-for-each
	  (λ (e) (draw-one-miscent type e))
	  live-misc-ents))
   miscent-render-order))

(define (draw-steaks textures)
  (vector-for-each
   (λ (ent)
	 (and ent (eq? 'steak (miscent-type ent))
		  (let* ([render-x (+ playfield-render-offset-x (miscent-x ent))]
				 [render-y (+ playfield-render-offset-y (miscent-y ent))]
				 [livetime (miscent-livetime ent)]
				 [rot (fl* 15.0 (flsin (inexact (/ livetime 15))))])
			(draw-sprite-with-scale-rotation
			 textures 'aura-blue
			 (fxmod (fx* 2 livetime) 360)
			 (fl+ 1.25 (fl* 0.25 (flsin (inexact (/ livetime 8)))))
			 render-x render-y -1)
			(draw-sprite-with-rotation
			 textures 'steak rot render-x render-y -1)
			(when show-hitboxes
			  (raylib:draw-rectangle-rec
			   (fl- render-x 10.0) (fl- render-y 10.0) 20.0 20.0
			   red)))))
   live-misc-ents))

(define (ease-to-impl getx gety setx sety
					  easer x y duration obj)
  (define x0 (getx obj))
  (define y0 (gety obj))
  (do [(i 0 (fx1+ i))]
	  [(fx> i duration)]
	(let* ([progress (/ i duration)]
		   [eased (easer (clamp progress 0.0 1.0))]
		   [x (fl+ x0 (fl* eased (fl- x x0)))]
		   [y (fl+ y0 (fl* eased (fl- y y0)))])
	  (setx obj x)
	  (sety obj y))
	(yield)))

(define (ease-to easer x y duration enm)
  (ease-to-impl ex ey enm-x-set! enm-y-set!
				easer x y duration enm))

(define (ease-bullet-to easer x y duration blt)
  (ease-to-impl bx by bullet-x-set! bullet-y-set!
				easer x y duration blt))

;; points must be a whole spline (see truncate-to-whole-spline)
(define (move-on-spline points segment->config enm)
  (do [(segment 0 (add1 segment))
	   (i 0 (+ i 3))]
	  [(= i (sub1 (vlen points)))]
	(let-values ([(easer duration) (segment->config segment)]
				 [(p0) (vnth points i)]
				 [(p1) (vnth points (+ 1 i))]
				 [(p2) (vnth points (+ 2 i))]
				 [(p3) (vnth points (+ 3 i))])
	  ;; NB: I know that movement along a curve actually isn't trivial,
	  ;; and doing steps like this isn't going to give me exact results,
	  ;; but it works well enough for what we're doing in this game
	  (do [(j 0 (fx1+ j))]
		  [(fx> j duration)]
		(let* ([progress (/ j duration)]
			   [eased (easer (clamp progress 0.0 1.0))]
			   [p (eval-bezier-cubic p0 p1 p2 p3 eased)])
		  (enm-x-set! enm (v2x p))
		  (enm-y-set! enm (v2y p)))
		(yield)))))

(define (declare-spell boss idx)
  (define descriptor (vnth spells idx))
  (define bossinfo (enm-extras boss))
  (when (is-liveplay)
	(let ([history (vnth (assqdr 'spell-history play-data) idx)])
	  (set-cdr! history (add1 (cdr history))))
	(save-play-data play-data))
  (bossinfo-active-spell-id-set!
   bossinfo idx)
  (bossinfo-active-spell-bonus-set!
   bossinfo (+ (* 100 item-value) (spell-descriptor-bonus descriptor)))
  (bossinfo-remaining-timer-set! bossinfo (spell-descriptor-duration descriptor))
  (bossinfo-total-timer-set! bossinfo (spell-descriptor-duration descriptor))
  (enm-superarmor-set! boss 120)
  (bossinfo-max-health-set! bossinfo (spell-descriptor-health descriptor))
  (enm-health-set! boss (spell-descriptor-health descriptor))
  (enm-initial-health-set! boss (enm-health boss))
  (raylib:play-sound (sebundle-spelldeclare sounds))
  (bossinfo-active-attack-failed-set! bossinfo #f))

(define declare-nonspell
  (case-lambda
	[(boss duration-frames health)
	 (declare-nonspell boss duration-frames health '((bomb-frag . 1)))]
	[(boss duration-frames health drops)
	 (define bossinfo (enm-extras boss))
	 (bossinfo-remaining-timer-set! bossinfo duration-frames)
	 (bossinfo-total-timer-set! bossinfo duration-frames)
	 (bossinfo-max-health-set! bossinfo health)
	 (enm-health-set! boss health)
	 (enm-initial-health-set! boss health)
	 (enm-drops-set! boss drops)]))

(define common-spell-postlude
  (case-lambda
	[(bossinfo enm)
	 (common-spell-postlude bossinfo enm (constantly #f))]
	;; exbonus-provider: nullary function of #f or an extra bonus
	;; to be granted for this spell. only granted if the original spell bonus
	;; would have been granted, i.e. the spell was captured.
	[(bossinfo enm exbonus-provider)
	 (define timeout-fail
	   (and (not (= -1 (bossinfo-max-health bossinfo)))
			(positive? (enm-health enm))))
	 (define bonus (and (not timeout-fail)
						(not (bossinfo-active-attack-failed bossinfo))
						(calculate-spell-bonus bossinfo)))
	 (define failed (or (not bonus) (nonpositive? bonus)))
	 (define spid (bossinfo-active-spell-id bossinfo))
	 ((if (enm-hasflag? enm (enmflag autocollect))
		  spawn-drops-with-autocollect
		  spawn-drops)
	  ((if failed spell-descriptor-failed-drops spell-descriptor-drops)
	   (vnth spells (bossinfo-active-spell-id bossinfo)))
	  (if (memq spid '(6 10)) middle-boss-x (ex enm))
	  (if (memq spid '(6 10)) middle-boss-y (ey enm)))
	 (raylib:play-sound (sebundle-shoot0 sounds))
	 (when timeout-fail
	   (raylib:play-sound (sebundle-laugh sounds)))
	 (unless failed
	   (raylib:play-sound (sebundle-spellcapture sounds))
	   (set! current-score (+ current-score bonus))
	   (when (is-liveplay)
		 (let ([history (vnth (assqdr 'spell-history play-data) spid)])
		   (set-car! history (add1 (car history))))
		 (save-play-data play-data))
	   (when-let ([exbonus (exbonus-provider)])
		 (spawn-particle
		  (particletype spellbonus)
		  0.0 100.0 180
		  (format "EX Bonus!! ~:d" exbonus))
		 (set! current-score (+ current-score exbonus))))
	 (spawn-particle
	  (particletype spellbonus)
	  ;; Position dynamically calculated at render to avoid
	  ;; the enemy tasks needing to access the fonts.
	  0.0 75.0 180
	  (if failed
		  "Bonus Failed..."
		  (format "GET Spell Bonus!! ~:d" bonus)))
	 (spawn-particle
	  (particletype enmdeath)
	  (+ (ex enm) (centered-roll visual-rng 20.0))
	  (+ (ey enm) (centered-roll visual-rng 20.0))
	  30 '((start-radius . 2)
		   (end-radius . 85)))
	 (vector-for-each
	  (λ (e)
		(when (and e (not (is-boss? e)))
		  (kill-enemy e #t)))
	  live-enm)
	 (cancel-all #t)
	 (bossinfo-remaining-timer-set! bossinfo 0)
	 (bossinfo-active-spell-bonus-set! bossinfo #f)
	 (bossinfo-active-spell-id-set!
	  bossinfo #f)]))

(define common-nonspell-postlude
  (case-lambda
	[(bossinfo enm)
	 (common-nonspell-postlude bossinfo enm #f)]
	[(bossinfo enm nodelay)
	 (vector-for-each
	  (λ (e)
		(when (and e (not (is-boss? e)))
		  (kill-enemy e #t)))
	  live-enm)
	 (cancel-all #t)
	 (raylib:play-sound (sebundle-shoot0 sounds))
	 (spawn-enm-drops enm)
	 (bossinfo-remaining-timer-set! bossinfo 0)
	 (unless nodelay
	   (wait 60))
	 (bossinfo-healthbars-set!
	  bossinfo
	  (vector-pop (bossinfo-healthbars bossinfo)))]))

;; If short, only explodes once and doesn't drift, and also doesn't delete the boss
(define (common-boss-postlude bossinfo enm short)
  (unless short
	(raylib:play-sound (sebundle-bossdie sounds))
	(spawn-task "particles"
	  (λ (task)
		(dotimes 90
		  (spawn-particle
		   (particletype maple)
		   (fl+ (ex enm) (centered-roll visual-rng 5.0))
		   (fl+ (ey enm) (centered-roll visual-rng 5.0))
		   60 `((speed . ,(fl+ (centered-roll visual-rng 0.75) 1.5))
				(dir . ,(centered-roll visual-rng pi))
				(rot . ,(fl* (roll visual-rng) 360.0))
				(initsz . 55.0)))
		  (yield)))
	  (constantly #t))
	(ease-to values
			 (fl+ (ex enm) (centered-roll game-rng 40.0))
			 (fl+ (ey enm) (centered-roll game-rng 30.0))
			 90 enm))
  (raylib:play-sound (sebundle-bossdie sounds))
  (set! screenshake (if short 20 60))
  (cancel-all #t)
  (dotimes 90
	(spawn-particle
	 (particletype maple)
	 (fl+ (ex enm) (centered-roll visual-rng 2.0))
	 (fl+ (ey enm) (centered-roll visual-rng 2.0))
	 60 `((speed . ,(fl+ (centered-roll visual-rng 1.5) 2.5))
		  (dir . ,(centered-roll visual-rng pi))
		  (rot . ,(fl* (roll visual-rng) 360.0))
		  (initsz . 70.0))))
  (unless short
	(delete-enemy enm)))

(define (boss-standard-wander-once enm min-dx max-dx duration)
  (define (pick-next-y)
	(clamp (fl+ (ey enm)
				(centered-roll game-rng 20.0))
		   80.0 140.0))
  (define (pick-next-x)
	(define ox (ex enm))
	(define mag (fx2fl (+ min-dx (roll game-rng (- max-dx min-dx)))))
	(cond
	 [(fl< ox -110.0)
	  (fl+ ox mag)]
	 [(fl< ox -65.0)
	  (if (fl< (roll game-rng) 0.3333)
		  (fl- ox mag)
		  (fl+ ox mag))]
	 [(fl< ox 65.0)
	  (if (fl< (roll game-rng) 0.5)
		  (fl- ox mag)
		  (fl+ ox mag))]
	 [(fl< ox 110.0)
	  (if (fl< (roll game-rng) 0.3333)
		  (fl+ ox mag)
		  (fl- ox mag))]
	 [else (fl- ox mag)]))
  (ease-to ease-in-out-quad (pick-next-x) (pick-next-y) duration enm))

(define (tick-bomb)
  (define (bomb-sweep-x-left-hitbox)
	(values (- bomb-sweep-x-left 40.0)
			playfield-min-y
			40
			playfield-height))

  (define (bomb-sweep-x-right-hitbox)
	(values bomb-sweep-x-right
			playfield-min-y
			40
			playfield-height))

  (define (bomb-sweep-y-up-hitbox)
	(values playfield-min-x
			(- bomb-sweep-y-up 40.0)
			playfield-width
			40))

  (define (bomb-sweep-y-down-hitbox)
	(values playfield-min-x
			bomb-sweep-y-down
			playfield-width
			40))
  (when (= bombing (- bombing-max bomb-initial-phase-length))
	(raylib:play-sound (sebundle-oldvwoopfast sounds)))
  (when (<= bombing (- bombing-max bomb-initial-phase-length))
	(let ([progress (ease-out-expo
					 (inexact (/ (- bomb-noninitial-phase-length bombing)
								 bomb-noninitial-phase-length)))]
		  [bomb-sweep-x-left-max
		   (max playfield-min-x (- initial-bomb-sweep-x-left 290))]
		  [bomb-sweep-x-right-max
		   (min playfield-max-x (+ initial-bomb-sweep-x-right 290))]
		  [bomb-sweep-y-up-max
		   (max playfield-min-y (- initial-bomb-sweep-y-up 365))]
		  [bomb-sweep-y-down-max
		   (min playfield-max-y (+ initial-bomb-sweep-y-down 365))])
	  (set! bomb-sweep-x-left
			(lerp initial-bomb-sweep-x-left bomb-sweep-x-left-max progress))
	  (set! bomb-sweep-x-right
			(lerp initial-bomb-sweep-x-right bomb-sweep-x-right-max progress))
	  (set! bomb-sweep-y-up
			(lerp initial-bomb-sweep-y-up bomb-sweep-y-up-max progress))
	  (set! bomb-sweep-y-down
			(lerp initial-bomb-sweep-y-down bomb-sweep-y-down-max progress))))
  (let-values ([(xlx xly xlw xlh) (bomb-sweep-x-left-hitbox)]
			   [(xrx xry xrw xrh) (bomb-sweep-x-right-hitbox)]
			   [(yux yuy yuw yuh) (bomb-sweep-y-up-hitbox)]
			   [(ydx ydy ydw ydh) (bomb-sweep-y-down-hitbox)])
	(vector-for-each
	 (λ (blt)
	   (when (and blt (bullet-active? blt))
		 (let ([x (bx blt)]
			   [y (by blt)]
			   [hit-radius (bullet-hit-radius (bullet-type blt))])
		   (when (or (check-collision-circle-rec x y hit-radius
												 xlx xly xlw xlh)
					 (check-collision-circle-rec x y hit-radius
												 xrx xry xrw xrh)
					 (check-collision-circle-rec x y hit-radius
												 yux yuy yuw yuh)
					 (check-collision-circle-rec x y hit-radius
												 ydx ydy ydw ydh))
			 (cancel-bullet-with-drop blt 'small-piv)))))
	 live-bullets)
	(vector-for-each
	 (λ (enm)
	   (when enm
		 (let-values ([(x y w h) (enm-hurtbox enm)])
		   (when (or (check-collision-recs x y w h xlx xly xlw xlh)
					 (check-collision-recs x y w h xrx xry xrw xrh)
					 (check-collision-recs x y w h yux yuy yuw yuh)
					 (check-collision-recs x y w h ydx ydy ydw ydh))
			 (damage-enemy enm 35 #f)))))
	 live-enm))
  (set! bombing (sub1 bombing)))

(define (tick-player)
  (when (fxpositive? bombing)
	(tick-bomb))
  (when (fxpositive? iframes)
	(set! iframes (sub1 iframes)))
  (when (fxpositive? respawning)
	(set! respawning (sub1 respawning)))
  (when (fxpositive? death-timer)
	(set! death-timer (sub1 death-timer))
	(when (zero? death-timer)
	  (kill-player)))

  ;; set the option positions
  (let ([progress (ease-out-cubic (/ focus-frames max-focus-frames))])
	(vector-set! option-xs 0
				 (lerp (- player-x 35) (- player-x 25) progress))
	(vector-set! option-ys 0
				 (lerp player-y (- player-y 18) progress))
	(vector-set! option-xs 1
				 (lerp (- player-x 17) (- player-x 10) progress))
	(vector-set! option-ys 1
				 (lerp (- player-y 30) (- player-y 35) progress))
	(vector-set! option-xs 2
				 (lerp (+ player-x 17) (+ player-x 10) progress))
	(vector-set! option-ys 2
				 (lerp (- player-y 30) (- player-y 35) progress))
	(vector-set! option-xs 3
				 (lerp (+ player-x 35) (+ player-x 25) progress))
	(vector-set! option-ys 3
				 (lerp player-y (- player-y 17) progress))))

;; initialized after config read
;; alist of vkey-enum-set (which should only have one vkey in it) -> key code
;; not really a mapping, just a cache so we don't construct a new enumset
;; every time we read input
(define keybindings '())
(define (refresh-keybindings)
  (set! keybindings
		(map (λ (pair)
			   (cons (vkeys-proc (list (car pair)))
					 (cdr pair)))
			 (assqdr 'keybindings config))))
(define padmappings '())
(define (refresh-padmappings)
  (set! padmappings
		(map (λ (pair)
			   (cons (vkeys-proc (list (car pair)))
					 (cdr pair)))
			 (assqdr 'padmappings config))))
(define render-target-scaling-dirty #t)
(define (refresh-render-target-scaling render-texture-inner)
  (when render-target-scaling-dirty
	(scaling-mode-complete-case (assqdr 'scaling-mode config)
	  [(nearest)
	   	;; raylib.h TextureFilter::TEXTURE_FILTER_POINT
	   (raylib:set-texture-filter render-texture-inner 0)]
	  [(linear)
	   ;; raylib.h TextureFilter::TEXTURE_FILTER_BILINEAR
	   (raylib:set-texture-filter render-texture-inner 1)])
	(set! render-target-scaling-dirty #f)))

(define-record-type inputset
  (fields
   ;; List of raw integer codes obtained from raylib GetKeyPressed.

   ;; Used in the key rebind menu, but if we need to use it at any time,
   ;; we need to drain it every frame,
   ;; or else raylib will stop populating the internal queue once it fills.
   edge-pressed-raw
   ;; same as above but for gamepad
   edge-pressed-gamepad-raw
   ;; these are enumsets of vkey
   edge-pressed
   edge-released
   level-pressed)
  (sealed #t))

;; gathers the pending input to be used for the current frame
;; No gameplay-facing keys should be checked outside this function.
;; Debug-facing keys can still be checked outside.
(define last-stick-vkeys empty-vkeys)
(define (gather-pad-input)
  (define pad (assqdr 'gamepad-id config))
  (define stick-x
	(let ([v (raylib:get-gamepad-axis-movement pad 0)])
	  (if (fl< (flabs v) (assqdr 'x-deadzone config)) 0.0 v)))
  (define stick-y
	(let ([v (raylib:get-gamepad-axis-movement pad 1)])
	  (if (fl< (flabs v) (assqdr 'y-deadzone config)) 0.0 v)))
  (define stick-vkeys
	(enum-set-union
	 (exclusive-cond
	   [(flpositive? stick-x) (vkeys right)]
	   [(flnegative? stick-x) (vkeys left)]
	   [else empty-vkeys])
	 (exclusive-cond
	   [(flpositive? stick-y) (vkeys down)]
	   [(flnegative? stick-y) (vkeys up)]
	   [else empty-vkeys])))
  (define stick-edge-press (enum-set-difference stick-vkeys last-stick-vkeys))
  (define stick-edge-release (enum-set-difference last-stick-vkeys stick-vkeys))
  ;; so GetGamepadButtonPressed is a single variable that is updated once a frame
  ;; it isn't really a queue like GetKeyPressed suitable for use in the rebinding
  ;; screen. Instead, we'll just hackily iterate all the possible buttons and see
  ;; which were pressed this frame...
  (define edge-pressed-gamepad-raw
	(filter
	 (λ (k) (raylib:is-gamepad-button-pressed pad k))
	 (cdr (iota 32)))) ;; MAX_GAMEPAD_BUTTONS in raylib
  (define level-pressed
	(enum-set-union
	 stick-vkeys
	 (fold-left
	  (λ (acc pair)
		(if (raylib:is-gamepad-button-down pad (cdr pair))
			(enum-set-union acc (car pair))
			acc))
	  empty-vkeys padmappings)))
  (define edge-pressed
	(enum-set-union
	 stick-edge-press
	 (fold-left
	  (λ (acc pair)
		(if (raylib:is-gamepad-button-pressed pad (cdr pair))
			(enum-set-union acc (car pair))
			acc))
	  empty-vkeys padmappings)))
  (define edge-released
	(enum-set-union
	 stick-edge-release
	 (fold-left
	  (λ (acc pair)
		(if (raylib:is-gamepad-button-released pad (cdr pair))
			(enum-set-union acc (car pair))
			acc))
	  empty-vkeys padmappings)))
  (set! last-stick-vkeys stick-vkeys)
  (make-inputset
   '() edge-pressed-gamepad-raw
   edge-pressed edge-released level-pressed))

(define (gather-keyboard-input)
  (define edge-pressed-raw
	(let loop ([result '()]
			   [k (raylib:get-key-pressed)])
	  (if (zero? k)
		  (reverse! result)
		  (loop (cons k result) (raylib:get-key-pressed)))))
  (define level-pressed
	(fold-left
	 (λ (acc pair)
	   (if (raylib:is-key-down (cdr pair))
		   (enum-set-union acc (car pair))
		   acc))
	 empty-vkeys keybindings))
  (define edge-pressed
	(fold-left
	 (λ (acc pair)
	   (if (raylib:is-key-pressed (cdr pair))
		   (enum-set-union acc (car pair))
		   acc))
	 empty-vkeys keybindings))
  (define edge-released
	(fold-left
	 (λ (acc pair)
	   (if (raylib:is-key-released (cdr pair))
		   (enum-set-union acc (car pair))
		   acc))
	 empty-vkeys keybindings))
  (make-inputset edge-pressed-raw '() edge-pressed edge-released level-pressed))
(define (gather-input)
  (define pad (gather-pad-input))
  (define kb (gather-keyboard-input))
  (if (raylib:is-window-focused)
	  (make-inputset
	   (inputset-edge-pressed-raw kb)
	   (inputset-edge-pressed-gamepad-raw pad)
	   (enum-set-union (inputset-edge-pressed pad) (inputset-edge-pressed kb))
	   (enum-set-union (inputset-edge-released pad) (inputset-edge-released kb))
	   (enum-set-union (inputset-level-pressed pad) (inputset-level-pressed kb)))
	  kb))

(define left-boss-x -127.0)
(define left-boss-y 117.0)
(define middle-boss-x 0.0)
(define middle-boss-y 90.0)
(define right-boss-x 127.0)
(define right-boss-y 117.0)

(define (blank-bossinfo name name-color)
  (make-bossinfo name name-color
				 #f frames 0.0 0.0
				 #f #f #f 0 0 0 (immutable-vector)))
(define (blank-doremi-bossinfo)
  (blank-bossinfo "Harukaze Doremi" doremi-color))
(define (blank-hazuki-bossinfo)
  (blank-bossinfo "Fujiwara Hazuki" hazuki-color))
(define (blank-aiko-bossinfo)
  (blank-bossinfo "Senoo Aiko" aiko-color))

(define (handle-dialogue-skip)
  (define dialogue (stage-ctx-dialogue current-stage-ctx))
  (when (and dialogue
			 (not (memq (car (dialogue-ctx-pin dialogue))
						'(pin fullauto)))
			 (case (dialogue-ctx-id dialogue)
			   [(prebattle)
				(let-values ([(doremi hazuki aiko) (find-bosses)])
				  (and doremi hazuki aiko))]
			   [(finalspell) #f]
			   [(postbattle) #t]))
	(stage-ctx-dialogue-set! current-stage-ctx #f)))

(define (cannot-advance-dialogue?)
  (let ([timing (dialogue-ctx-pin (stage-ctx-dialogue current-stage-ctx))])
	(and (memq (cdr timing) '(pin fullauto))
		 (fx< frames (car timing)))))

(define (handle-dialogue-autoadvance)
  (when-let ([dctx (stage-ctx-dialogue current-stage-ctx)])
	(let ([timing (dialogue-ctx-pin dctx)])
	  (when (and (memq (cdr timing) '(auto fullauto))
				 (fx>= frames (car timing)))
		(handle-dialogue-advance dctx)))))

(define (handle-dialogue-specials dctx idx)
  (define row (vnth (dialogue-ctx-data dctx) idx))
  (define speaker (assqdr 'type row))
  (unless (assq 'noportrait row)
	(if (eq? speaker 'reimu)
		(dialogue-ctx-reimu-spoken-set! dctx #t)
		(dialogue-ctx-last-enemy-speaker-set! dctx speaker)))
  (let* ([evt (assq 'event row)]
		 [timing (assq 'timing row)]
		 [dur (and timing (cadr timing))])
	(if timing
		(dialogue-ctx-pin-set!
		 dctx
		 ;; adjust timestamp to be absolute instead of relative
		 (cons (+ frames dur) (cddr timing)))
		(dialogue-ctx-pin-set! dctx '(-1 . #f)))
	(when evt
	  (case (cdr evt)
		[(doremi-enter)
		 (let ([enm (spawn-enemy (enmtype boss-doremi) 100.0 -100.0 500
								 (λ (task enm)
								   (spawn-particle (particletype doremi-title)
												   0.0 240.0 240 #f)
								   (ease-to ease-out-cubic middle-boss-x middle-boss-y
											dur enm))
								 '()
								 (constantly #f))])
		   (enm-extras-set! enm (blank-doremi-bossinfo)))]
		[(hazuki-enter)
		 (let ([enm (spawn-enemy (enmtype boss-hazuki) 100.0 -100.0 500
								 (λ (task enm)
								   (spawn-particle (particletype hazuki-title)
												   0.0 240.0 240 #f)
								   (ease-to ease-out-cubic left-boss-x left-boss-y
											dur enm))
								 '()
								 (constantly #f))])
		   (enm-extras-set! enm (blank-hazuki-bossinfo)))]
		[(aiko-enter)
		 (let ([enm (spawn-enemy (enmtype boss-aiko) 100.0 -100.0 500
								 (λ (task enm)
								   (spawn-particle (particletype aiko-title)
												   0.0 240.0 240 #f)
								   (ease-to ease-out-cubic right-boss-x right-boss-y
											dur enm))
								 '()
								 (constantly #f))])
		   (enm-extras-set! enm (blank-aiko-bossinfo)))]
		[(chargesound-delayed)
		 (spawn-task "delayed sound"
		   (λ (task)
			 (wait 100)
			 (raylib:play-sound (sebundle-longcharge sounds)))
		   (constantly #t))]
		[(chargesound)
		 (raylib:play-sound (sebundle-longcharge sounds))]))))

(define (show-dialogue id path)
  (define dctx
	(make-dialogue-ctx
	 id (with-input-from-file path read)
	 0 '(-1 . #f) #f #f))
  (set! start-shot-frames -1)
  (stage-ctx-dialogue-set! current-stage-ctx dctx)
  (handle-dialogue-specials dctx 0))

(define (handle-dialogue-advance dctx)
  (let ([next-idx (add1 (dialogue-ctx-idx dctx))])
	(cond
	 [(cannot-advance-dialogue?) (void)]
	 [(= (vlen (dialogue-ctx-data dctx))
		 next-idx)
	  (stage-ctx-dialogue-set! current-stage-ctx #f)]
	 [else
	  (dialogue-ctx-idx-set! dctx next-idx)
	  (raylib:play-sound (sebundle-playershoot sounds))
	  (handle-dialogue-specials dctx next-idx)])))

(define (handle-game-input inputs)
  (define level-pressed (inputset-level-pressed inputs))
  (define edge-pressed (inputset-edge-pressed inputs))
  (define edge-released (inputset-edge-released inputs))
  (set! focused-immediate (enum-set-member? (vkey focus) level-pressed))
  (if focused-immediate
	  (when (fx< focus-frames max-focus-frames)
		(set! focus-frames (fx1+ focus-frames)))
	  (when (fx> focus-frames 0)
		(set! focus-frames (fx1- focus-frames))))
  (when (and (fxzero? death-timer) (fxzero? respawning))
	;; don't allow moving between hit/death
	(handle-player-movement level-pressed))
  (when (enum-set-member? (vkey skip-dialogue) edge-pressed)
	(handle-dialogue-skip))
  (when (enum-set-member? (vkey shoot) level-pressed)
	(when (enum-set-member? (vkey shoot) edge-pressed)
	  (if-let ([d (stage-ctx-dialogue current-stage-ctx)])
		(begin
		  (handle-dialogue-advance d)
		  (unless (stage-ctx-dialogue current-stage-ctx)
			;; if this shot press closed the dialogue, also allow the player to start
			;; shooting
			(set! start-shot-frames frames)))
		(set! start-shot-frames frames)))
	(when (and (fxzero? respawning) (not (fx= -1 start-shot-frames)))
	  (when (= 5 (mod (fx- frames start-shot-frames) 10))
		(vector-for-each
		 (λ (x y)
		   (spawn-misc-ent (miscenttype needle) x y -10 0))
		 option-xs option-ys))
	  (when (zero? (mod (fx- frames start-shot-frames) 5))
		(let ([y (- player-y 20)])
		  (spawn-misc-ent (miscenttype mainshot) (- player-x 10) y
						  -10 0)
		  (spawn-misc-ent (miscenttype mainshot) (+ player-x 10) y
						  -10 0)
		  (raylib:play-sound (sebundle-playershoot sounds))))))

  (when (enum-set-member? (vkey shoot) edge-released)
	(set! start-shot-frames -1))
  (when (and (cheats-on?) (raylib:is-key-pressed key-f1))
	(set! force-invincible (not force-invincible)))
  (when (and (cheats-on?) (raylib:is-key-pressed key-f3))
	(set! show-hitboxes (not show-hitboxes)))
  (when (and
		 (enum-set-member? (vkey bomb) edge-pressed)
		 (not (paused?))
		 (zero? bombing)
		 (zero? respawning)
		 (>= bomb-stock 1)
		 (not (stage-ctx-dialogue current-stage-ctx)))
	(fail-current-attack)
	(set! death-timer 0)
	(set! bombing bombing-max)
	(set! iframes 180)
	(set! bomb-stock (sub1 bomb-stock))
	(stage-ctx-bombed-or-died-set! current-stage-ctx #t)
	(autocollect-all-items)
	(raylib:play-sound (sebundle-spelldeclare sounds))
	(cancel-all #f)
	(set! bomb-sweep-x-left (- player-x 50.0))
	(set! initial-bomb-sweep-x-left bomb-sweep-x-left)
	(set! bomb-sweep-x-right (+ player-x 50.0))
	(set! initial-bomb-sweep-x-right bomb-sweep-x-right)
	(set! bomb-sweep-y-down (+ player-y 50.0))
	(set! initial-bomb-sweep-y-down bomb-sweep-y-down)
	(set! bomb-sweep-y-up (- player-y 50.0))
	(set! initial-bomb-sweep-y-up bomb-sweep-y-up))
  (when (cheats-on?)
	(when (raylib:is-key-pressed key-period)
	  (set! chapter-select (min (add1 chapter-select) 31)))
	(when (raylib:is-key-pressed key-comma)
	  (set! chapter-select (max (sub1 chapter-select) 0)))
	(when (and (not (paused?)) (raylib:is-key-pressed key-r))
	  (reset-to chapter-select))
	(when (raylib:is-key-pressed key-a)
	  (when (> spline-editor-selected-position 0)
		(set! spline-editor-selected-position
			  (sub1 spline-editor-selected-position))))
	(when (raylib:is-key-pressed key-d)
	  (set! spline-editor-selected-position (add1 spline-editor-selected-position)))
	(when (raylib:is-key-pressed key-s)
	  (if (<= 0 spline-editor-selected-position (sub1 (vlen spline-editor-positions)))
		  (vector-set! spline-editor-positions spline-editor-selected-position
					   (vec2 player-x player-y))
		  (set! spline-editor-positions (vector-add spline-editor-positions
													(vec2 player-x player-y)))))
	(when (and (raylib:is-key-pressed key-f)
			   (not (zero? (vlen spline-editor-positions))))
	  (set! spline-editor-positions (vector-pop spline-editor-positions)))))

;; NEVER for gameplay!
(define level-pressed-input-for-display empty-vkeys)

(define (handle-input)
  (define inputs (gather-input))
  (define ep (inputset-edge-pressed inputs))
  (cond
   [(not (null? gui-stack))
	((gui-handle-input (car gui-stack)) (car gui-stack) inputs)]
   [else
	(if (is-liveplay)
		(begin
		  (let ([r (make-replay-record
					frames (enum-set->list ep)
					(enum-set->list (inputset-edge-released inputs))
					(enum-set->list (inputset-level-pressed inputs)))])
			(when (= 1 (fxmod frames 100))
			  (save-rng-state r))
			(when-let ([paused-at (stage-ctx-paused-at current-stage-ctx)])
			  (let* ([elapsed (time-difference (current-time 'time-monotonic)
											   paused-at)]
					 [fmt (format "~,2f"
								  (inexact
								   (+ (time-second elapsed)
									  (/ (time-nanosecond elapsed) 1000000000))))])
				(save-pause-duration r fmt))
			  (stage-ctx-paused-at-set! current-stage-ctx #f))
			(stage-ctx-replay-output-set!
			 current-stage-ctx
			 (cons r (stage-ctx-replay-output current-stage-ctx))))
		  (handle-game-input inputs))
		(let* ([v (stage-ctx-replay-records current-stage-ctx)]
			   [idx (stage-ctx-replay-idx current-stage-ctx)])
		  (if (>= idx (vlen v))
			  (begin
				(play-music (musbundle-lupinasu-no-komoriuta-piano music))
				(replace-gui (mk-pause-gui (pausetype replaydone))))
			  (let* ([r (vnth v idx)]
					 [level-pressed (vkeys-proc (vnth r 3))])
				(assert (= (vnth r 0) frames))
				(when (vnth r 4)
				  (assert (equal? (vnth r 4)
								  (pseudo-random-generator->vector game-rng))))
				(when (vnth r 5)
				  (spawn-particle
				   (particletype text-hint) 0.0 20.0 90
				   `((text . ,(string-append "Paused for " (vnth r 5) "s"))
					 (size . 24.0)
					 (color . #xff0000ff))))
				(set! level-pressed-input-for-display level-pressed)
				(handle-game-input
				 (make-inputset '() '()
								(vkeys-proc (vnth r 1))
								(vkeys-proc (vnth r 2))
							    level-pressed))
				(stage-ctx-replay-idx-set! current-stage-ctx
										   (fx1+ idx))))))

	(when (enum-set-member? (vkey pause) ep)
	  (set! gui-stack (cons (mk-pause-gui
							 (if (is-liveplay)
								 (pausetype normal)
								 (pausetype replay)))
							gui-stack))
	  (raylib:play-sound (sebundle-pause sounds))
	  (stage-ctx-paused-at-set! current-stage-ctx (current-time 'time-monotonic))
	  (when current-music
		(raylib:pause-music-stream current-music)))

	(when (enum-set-member? (vkey screenshot) ep)
	  (let ([d (current-date)])
		(raylib:take-screenshot
		 (format "screenshot-~2,'0d-~2,'0d-~2,'0d-~2,'0d:~2,'0d:~2,'0d_~d.png"
				 (date-year d) (date-month d) (date-day d)
				 (date-hour d) (date-minute d) (date-second d)
				 (date-nanosecond d)))))]))

(define (handle-player-movement level-pressed)
  (define left-down (enum-set-member? (vkey left) level-pressed))
  (define right-down (enum-set-member? (vkey right) level-pressed))
  (define up-down (enum-set-member? (vkey up) level-pressed))
  (define down-down (enum-set-member? (vkey down) level-pressed))
  (define dir (vec2 (fl+ (if left-down -1.0 0.0) (if right-down 1.0 0.0))
					(fl+ (if up-down -1.0 0.0) (if down-down 1.0 0.0))))
  (cond
   [(not (flzero? (v2x dir)))
	(set! player-dx-render (clamp (fx+ player-dx-render (exact (v2x dir))) -10 10))]
   [(< player-dx-render 0)
	(set! player-dx-render (fx1+ player-dx-render))]
   [(> player-dx-render 0)
	(set! player-dx-render (fx1- player-dx-render))])
  (if (not (and (flzero? (v2x dir)) (flzero? (v2y dir))))
	  (let* ([speed (if focused-immediate 2.25 4.125)]
			 [ndir (v2unit dir)]
			 [velvec (v2* ndir speed)]
			 [new-x (clamp (fl+ player-x (v2x velvec))
						   playfield-min-x playfield-max-x)]
			 [new-y (clamp (fl+ player-y (v2y velvec))
						   playfield-min-y playfield-max-y)])
		(set! player-x new-x)
		(set! player-y new-y)
		(set! last-player-movement-dir ndir))
	  (set! last-player-movement-dir v2zero))
  (when (< player-y poc-y)
	(autocollect-all-items)))

(define (get-player-render-pos)
  (if (fxpositive? respawning)
	  (let ([progress (/ (fx- respawning-max respawning)
						 respawning-max)]
			[start-y (+ playfield-max-y 5.0)]
			[end-y initial-player-y])
		(values (fx2fl playfield-render-offset-x)
				(+ (lerp start-y end-y progress) playfield-render-offset-y)))
	  (values (+ player-x playfield-render-offset-x)
			  (+ player-y playfield-render-offset-y))))

(define (draw-player textures)
  (define spellcaster (find-spellcaster))
  (define aiko-sp2 (and spellcaster
						(fx= 9 (bossinfo-active-spell-id (enm-extras spellcaster)))))
  (define aiko-sp2-overlay
	(and aiko-sp2 (fx>= (bossinfo-elapsed-frames (enm-extras spellcaster))
						120)))
  (define doremi-sp2 (and spellcaster
						  (fx= 7
							   (bossinfo-active-spell-id (enm-extras spellcaster)))))
  (define-values (render-player-x render-player-y)
	(get-player-render-pos))
  (when aiko-sp2-overlay
	(let* ([real-elapsed (fx- (bossinfo-elapsed-frames (enm-extras spellcaster)) 120)]
		   ;; render it just a bit bigger than the real thing, looks better
		   [radius (if (fx>= real-elapsed 60)
					   (fl+ graze-radius 5.0)
					   (lerp 0.0 (fl+ graze-radius 5.0)
							 (/ real-elapsed 60)))])
	(raylib:draw-circle-v render-player-x render-player-y
						  radius #x7cfc00e0)))
  (raylib:draw-texture-rec
   (txbundle-reimu textures)
   (cond
	[(fxzero? player-dx-render)
	 (let ([x-texture-index (truncate (mod (/ frames 9) 8))])
	   (make-rectangle (fx2fl (* 32 x-texture-index)) 0.0 32.0 48.0))]
	[(fx<= 1 player-dx-render 3)
	 (make-rectangle 32.0 96.0 32.0 48.0)]
	[(fx<= 4 player-dx-render 7)
	 (make-rectangle 64.0 96.0 32.0 48.0)]
	[(fx> player-dx-render 7)
	 (let ([x-texture-index (+ 3 (truncate (mod (/ frames 9) 5)))])
	   (make-rectangle (fx2fl (* 32 x-texture-index)) 96.0 32.0 48.0))]
	[(fx<= -3 player-dx-render -1)
	 (make-rectangle 32.0 48.0 32.0 48.0)]
	[(fx<= -7 player-dx-render -4)
	 (make-rectangle 64.0 48.0 32.0 48.0)]
	[else
	 (let ([x-texture-index (+ 3 (truncate (mod (/ frames 9) 5)))])
	   (make-rectangle (fx2fl (* 32 x-texture-index)) 48.0 32.0 48.0))])
   (fl- render-player-x 16.0) (fl- render-player-y 24.0)
   (if (and (player-invincible?) (< (mod frames 4) 2))
	   invincible-flash
	   -1))

  (when (positive? death-timer)
	(let ([radius (lerp 80.0 0.0 (/ (- deathbomb-time death-timer)
									deathbomb-time))])
	  (raylib:draw-circle-v render-player-x render-player-y radius #xff000088)))

  ;; options
  (vector-for-each
   (λ (x y)
	 (define render-x (+ x playfield-render-offset-x))
	 (define render-y (+ y playfield-render-offset-y))
	 (draw-sprite-with-rotation
	  textures 'option (fx2fl (fxmod (fx* frames 4) 360))
	  render-x render-y -1))
   option-xs option-ys)

  (unless aiko-sp2-overlay
	(let ([focus-progress (/ focus-frames max-focus-frames)])
	  (raylib:draw-circle-lines-v
	   render-player-x render-player-y
	   (if doremi-sp2 vacuum-radius-steak
		   (lerp vacuum-radius-unfocused vacuum-radius-focused focus-progress))
	   (override-alpha
		-1 (if doremi-sp2 160 (eround (lerp 16 128 focus-progress)))))))

  (when show-hitboxes
	(raylib:draw-circle-v render-player-x render-player-y graze-radius
						  green)
	(raylib:draw-circle-v render-player-x render-player-y hit-radius
						  red)
	(when aiko-sp2
	  (for-each
	   (λ (r)
		 (raylib:draw-rectangle-rec
		  (+ (rectangle-x r) playfield-render-offset-x)
		  (+ (rectangle-y r) playfield-render-offset-y)
		  (rectangle-width r) (rectangle-height r)
		  red))
	   aiko-sp2-horiz-rects)
	  (for-each
	   (λ (r)
		 (raylib:draw-rectangle-rec
		  (+ (rectangle-x r) playfield-render-offset-x)
		  (+ (rectangle-y r) playfield-render-offset-y)
		  (rectangle-width r) (rectangle-height r)
		  green))
	   aiko-sp2-vertical-rects))))

(define (draw-boss-portrait-single spellcaster textures)
  (define bossinfo (enm-extras spellcaster))
  (define elapsed-frames (bossinfo-elapsed-frames bossinfo))
  (let* ([tex (enmtype-case (enm-type spellcaster)
				[(boss-doremi) (txbundle-portrait-doremi textures)]
				[(boss-hazuki) (txbundle-portrait-hazuki textures)]
				[(boss-aiko) (txbundle-portrait-aiko textures)])]
		 [width (raylib:texture-width tex)]
		 [height (raylib:texture-height tex)]
		 [scale (if (eq? (enmtype boss-aiko) (enm-type spellcaster))
					(if (fx< elapsed-frames 90)
						1.0
						(lerp 1.0 2.5 (/ (fx- elapsed-frames 90) 30)))
					1.0)]
		 [x (enmtype-case (enm-type spellcaster)
			  [(boss-doremi) 300.0]
			  [(boss-hazuki) (lerp 300.0 225.0 (/ elapsed-frames 120))]
			  [(boss-aiko)
			   (if (fx< elapsed-frames 20)
				   (lerp 350.0 300.0 (/ elapsed-frames 20))
				   300.0)])]
		 [y (enmtype-case (enm-type spellcaster)
			  [(boss-doremi) (inexact (lerp (+ 250 playfield-min-render-y)
											(+ 150 playfield-min-render-y)
											(/ elapsed-frames 120)))]
			  [(boss-hazuki) (inexact (lerp (+ 200 playfield-min-render-y)
											(+ 250 playfield-min-render-y)
											(/ elapsed-frames 120)))]
			  [(boss-aiko) (fx2fl (+ 200 playfield-min-render-y))])]
		 [alpha (enmtype-case (enm-type spellcaster)
				  [(boss-doremi)
				   (cond
					[(fx< elapsed-frames 20)
					 (eround (lerp 0 250 (/ elapsed-frames 20)))]
					[(fx< elapsed-frames 80) 250]
					[else
					 (eround (lerp 250 0 (/ (fx- elapsed-frames 80) 40)))])]
				  [(boss-hazuki)
				   (cond
					[(fx< elapsed-frames 20)
					 (eround (lerp 0 250 (/ elapsed-frames 20)))]
					[(fx< elapsed-frames 90) 250]
					[else
					 (eround (lerp 250 0 (/ (fx- elapsed-frames 90) 30)))])]
				  [(boss-aiko)
				   (cond
					[(fx< elapsed-frames 30)
					 (eround (lerp 0 250 (/ elapsed-frames 30)))]
					[(fx< elapsed-frames 90) 250]
					[else
					 (eround (lerp 250 0 (/ (fx- elapsed-frames 90) 30)))])])])
	(raylib:with-matrix
	 (raylib:translatef x y 0.0)
	 (raylib:scalef scale scale 1.0)
	 (raylib:draw-texture-pro-fix
	  tex 0 0 width height
	  (make-rectangle (/ width 3.75 -2.0) (/ height 3.75 -2.0)
					  (/ width 3.75) (/ height 3.75))
	  v2zero 0.0
	  (fxior #xffffff00 alpha)))))

(define (draw-boss-portrait-group spellcaster textures)
  (define bossinfo (enm-extras spellcaster))
  (define elapsed-frames (bossinfo-elapsed-frames bossinfo))
  (let ([alpha (cond
				[(fx< elapsed-frames 20)
				 (eround (lerp 0 250 (/ elapsed-frames 20)))]
				[(fx< elapsed-frames 80) 250]
				[else
				 (eround (lerp 250 0 (/ (fx- elapsed-frames 80) 40)))])])
	(for-each
	 (λ (id)
	   (define tex (case id
					 [(hazuki) (txbundle-portrait-hazuki textures)]
					 [(doremi) (txbundle-portrait-doremi textures)]
					 [(aiko) (txbundle-portrait-aiko textures)]))
	   (define width (raylib:texture-width tex))
	   (define height (raylib:texture-height tex))
	   (define x (case id [(hazuki) 75.0] [(doremi) 225.0] [(aiko) 375.0]))
	   (define y (case id
				   [(hazuki aiko)
					(inexact (lerp (+ 200 playfield-min-render-y)
								   (+ 300 playfield-min-render-y)
								   (/ elapsed-frames 120)))]
				   [(doremi)
					(inexact (lerp (+ 250 playfield-min-render-y)
								   (+ 150 playfield-min-render-y)
								   (/ elapsed-frames 120)))]))
	   (raylib:draw-texture-pro-fix
		tex 0 0 width height
		(make-rectangle (fl+ x (/ width 3.75 -2.0))
						(fl+ y (/ height 3.75 -2.0))
						(/ width 3.75) (/ height 3.75))
		v2zero 0.0
		(fxior #xffffff00 alpha)))
	 '(hazuki aiko doremi))))

(define (draw-boss-portrait spellcaster textures)
  (define bossinfo (enm-extras spellcaster))
  (define spid (bossinfo-active-spell-id bossinfo))
  (define elapsed-frames (bossinfo-elapsed-frames bossinfo))
  (when (and spid (fx< elapsed-frames 120))
	(let*-values ([(doremi hazuki aiko) (find-bosses)]
				  [(spellcaster)
				   (find (λ (e) (and e (bossinfo-active-spell-id (enm-extras e))))
						 (list doremi hazuki aiko))])
	  (if (and doremi hazuki aiko)
		  (draw-boss-portrait-group spellcaster textures)
		  (draw-boss-portrait-single spellcaster textures)))))

(define (draw-boss-hud position enm textures fonts)
  (define bossinfo (enm-extras enm))
  (define remaining-timer (bossinfo-remaining-timer bossinfo))
  (define elapsed-frames (bossinfo-elapsed-frames bossinfo))
  (define spid (bossinfo-active-spell-id bossinfo))
  (define spname (and spid
					  (spell-descriptor-name (vnth spells spid))))
  (define healthbars (bossinfo-healthbars bossinfo))
  (raylib:draw-text-ex (fontbundle-bubblegum16 fonts)
					   (bossinfo-name bossinfo)
					   (fx2fl (+ playfield-min-render-x 5))
					   (fx2fl (+ playfield-min-render-y 5 (* position 15)))
					   16.0 0.0
					   (if (and (fl< player-x -70.0)
								(fl< player-y 80.0))
						   (override-alpha
							(bossinfo-name-color bossinfo) 128)
						   (bossinfo-name-color bossinfo)))
  (let loop ([x default-healthbar-start-x]
			 [i 0])
	(when (< i (vlen healthbars))
	  (let* ([hb (vnth healthbars i)]
			 [cur-atk-max-health (bossinfo-max-health bossinfo)]
			 [width0 (healthbar-width hb)]
			 [width
			  (cond
			   [(< i (sub1 (vlen healthbars))) width0]
			   [(zero? cur-atk-max-health) 0]
			   [else
				(eround (* (if (= -1 width0)
							   (if (fx<= elapsed-frames 30)
								   (* (- default-healthbar-end-x x)
									  (/ elapsed-frames 30))
								   (- default-healthbar-end-x x))
							   width0)
						   (if (= -1 cur-atk-max-health)
							   (/ remaining-timer (bossinfo-total-timer bossinfo))
							   (/ (enm-health enm) cur-atk-max-health))))])]
			 [alpha (if (fl< player-y 20.0) 128 255)])
		(raylib:draw-rectangle-gradient-v
		 x
		 (+ playfield-render-offset-y playfield-min-y 1)
		 width 5
		 (override-alpha (healthbar-top-color hb) alpha)
		 (override-alpha (healthbar-bottom-color hb) alpha))
		(loop (+ x (healthbar-width hb) (healthbar-post-padding hb))
			  (add1 i)))))
  (unless (fxzero? remaining-timer)
	(raylib:draw-text-ex (fontbundle-sharetechmono20 fonts)
						 (format "~2,'0d"
								 (exact (ceiling
										 (/ remaining-timer 60.0))))
						 (fx2fl (- playfield-max-render-x 18))
						 (fx2fl (- playfield-min-render-y 0))
						 20.0 0.0
						 (fxlogior
						  (cond
						   [(fx<= remaining-timer 300) #xf0808000]
						   [(fx<= remaining-timer 600) #xffb6c100]
						   [else #xffffff00])
						  (if (and (fl> player-x 110.0)
								   (fl< player-y 80.0))
							  #x80 #xff)))
	(when spname
	  (let*-values ([(bonus) (calculate-spell-bonus bossinfo)]
					[(history) (vnth (assqdr 'spell-history play-data) spid)]
					[(bonus-txt) (format "Bonus: ~11:d | History: ~2,'0d/~2,'0d"
										 bonus (car history) (cdr history))]
					[(bonus-width _) (raylib:measure-text-ex
									  (fontbundle-sharetechmono15 fonts)
									  bonus-txt 15.0 0.0)]
					[(bonus-x)
					 (+ playfield-render-offset-x
						-5.0
						(if (fx<= elapsed-frames 30)
							(+ playfield-max-x
							   (lerp 0.0 (fl- bonus-width)
									 (ease-out-cubic (/ elapsed-frames 30))))
							(+ playfield-max-x (fl- bonus-width))))]
					[(width height) (raylib:measure-text-ex
									 (fontbundle-cabin18 fonts)
									 spname 18.0 0.5)]
					[(spx) (+ playfield-render-offset-x
							  -5.0
							  (if (fx<= elapsed-frames 30)
								  (+ playfield-max-x
									 (lerp 0.0 (fl- width)
										   (ease-out-cubic (/ elapsed-frames 30))))
								  (+ playfield-max-x (fl- width))))]
					[(spy) (+ playfield-render-offset-y
							  (cond
							   [(fx<= elapsed-frames 45)
								(- playfield-max-y height 80.0)]
							   [(fx<= 45 elapsed-frames 90)
								(lerp
								 (- playfield-max-y height 80.0)
								 (+ playfield-min-y 15.0)
								 (ease-out-cubic (/ (fx- elapsed-frames 45) 45.0)))]
							   [else (+ playfield-min-y 15.0)]))]
					[(color) (if (fl< player-y 80.0)
								 #xffffff80 -1)])
		;; TODO: scissor when outside of playfield
		(raylib:draw-texture-pro-fix
		 (txbundle-boss-ui textures)
		 0 0 256 36
		 (make-rectangle (- playfield-max-render-x 256.0) (- spy 5.0) 256.0 36.0)
		 v2zero 0.0 color)
		(raylib:draw-text-ex
		 (fontbundle-cabin18 fonts) spname
		 spx spy
		 18.0 0.5 color)
		(raylib:draw-text-ex
		 (fontbundle-sharetechmono15 fonts) bonus-txt
		 bonus-x (+ spy height 5.0)
		 15.0 0.0 color))))
  (when (< playfield-min-x (ex enm) playfield-max-x)
	(draw-sprite textures 'enemy-indicator
				 (+ playfield-render-offset-x (ex enm))
				 (fx2fl (+ playfield-max-y playfield-render-offset-y 2))
				 #xffffffc0)))

(define dialog-dest-bounds
  (make-rectangle
   (fx2fl playfield-min-render-x)
   (fx2fl (- playfield-max-render-y 60))
   (fx2fl playfield-width)
   60.0))

(define (draw-dialogue textures fonts dctx)
  (define current (vnth (dialogue-ctx-data dctx) (dialogue-ctx-idx dctx)))
  (define speaker (assqdr 'type current))
  (define text-color
	(case speaker
	  [(reimu) -1]
	  [(doremi) doremi-color]
	  [(aiko) aiko-color]
	  [(hazuki) hazuki-color]))
  (define speaker-reimu (eq? 'reimu speaker))
  (define (draw-reimu-dialogue)
	(when (dialogue-ctx-reimu-spoken dctx)
	  (let* ([tex (txbundle-portrait-reimu textures)]
			 [width (raylib:texture-width tex)]
			 [height (raylib:texture-height tex)])
		(raylib:with-matrix
		 (raylib:translatef
		  (if speaker-reimu 160.0 130.0) (if speaker-reimu 250.0 280.0) 0.0)
		 (raylib:draw-texture-pro-fix
		  tex 0 0 width height
		  (make-rectangle (/ width 4.0 -2.0) (/ height 4.0 -2.0)
						  (/ width 4.0) (/ height 4.0))
		  v2zero 0.0
		  (if speaker-reimu -1 #xa0a0a0ff))))))
  (define (draw-enemy-dialogue)
	;; this will match the current speaker if they are an enemy, but it also doubles as
	;; "sticky" storage so the enemy can also be shown when reimu is speaking
	(when-let ([last-enm-speaker (dialogue-ctx-last-enemy-speaker dctx)])
	  (let* ([tex
			  (case last-enm-speaker
				[(doremi) (txbundle-portrait-doremi textures)]
				[(hazuki) (txbundle-portrait-hazuki textures)]
				[(aiko) (txbundle-portrait-aiko textures)])]
			 [width (raylib:texture-width tex)]
			 [height (raylib:texture-height tex)])
		(raylib:with-matrix
		 (raylib:translatef
		  (if speaker-reimu 350.0 320.0) (if speaker-reimu 280.0 250.0) 0.0)
		 (raylib:draw-texture-pro-fix
		  tex 0 0 width height
		  (make-rectangle (/ width 4.0 -2.0) (/ height 4.0 -2.0)
						  (/ width 4.0) (/ height 4.0))
		  v2zero 0.0
		  (if speaker-reimu #xa0a0a0ff -1))))))
  ;; draw whoever is not talking first so they're on the bottom
  (if speaker-reimu
	  (begin (draw-enemy-dialogue) (draw-reimu-dialogue))
	  (begin (draw-reimu-dialogue) (draw-enemy-dialogue)))
  (raylib:draw-rectangle-rec
   (rectangle-x dialog-dest-bounds)
   (rectangle-y dialog-dest-bounds)
   (rectangle-width dialog-dest-bounds)
   (rectangle-height dialog-dest-bounds)
   #x939393a0)
  (raylib:draw-texture-pro-fix
   (txbundle-dialog-box textures)
   0 0 368 60
   dialog-dest-bounds
   v2zero 0.0 -1)
  (raylib:draw-text-ex
   (fontbundle-cabin18 fonts)
   (assqdr 'text current)
   (fx2fl (+ playfield-min-render-x 10))
   (fx2fl (- playfield-max-render-y 50))
   18.0 0.0 text-color)
  (unless (cannot-advance-dialogue?)
	(raylib:draw-poly
	 (- playfield-max-render-x 20.0)
	 (fl+ (- playfield-max-render-y 20.0)
		  (if (fx< (fxmod frames 60) 30)
			  3.0 0.0))
	 3 5.0 90.0 -1)))

(define doremi-sp2-steaks-collected (box 0))
(define (draw-hud textures fonts)
  (raylib:draw-texture (txbundle-hud textures) 0 0 #xffffffff)
  (raylib:draw-text-ex
   (fontbundle-bubblegum24 fonts)
   (format "High: ~:d"
		   (let* ([hiscores (assqdr 'hiscore play-data)]
				  [hiscore (if (null? hiscores)
							   0 (score-entry-score (car hiscores)))])
			 (if (is-replay) hiscore (max hiscore current-score))))
   440.0 15.0 24.0 0.0 -1)
  (when (and (cheats-on?) (fx< (fxmod frames 30) 15))
	(raylib:draw-text "CHEATS ON" 440 38 10 #xff0000ff))
  (raylib:draw-text-ex
   (fontbundle-bubblegum24 fonts)
   (format "Score: ~:d" current-score)
   440.0 45.0 24.0 0.0 -1)
  (raylib:draw-text-ex
   (fontbundle-bubblegum24 fonts)
   "Life"
   440.0 75.0
   24.0 0.0 #xFF69FCFF)
  (raylib:draw-text-ex
   (fontbundle-bubblegum24 fonts)
   "Bomb"
   440.0 105.0
   24.0 0.0 #x72E57AFF)
  (raylib:draw-text-ex
   (fontbundle-bubblegum24 fonts)
   (format "Graze: ~d" graze)
   440.0 135.0
   24.0 0.0 -1)
  (raylib:draw-text-ex
   (fontbundle-bubblegum24 fonts)
   (format "Value: ~:d" item-value)
   440.0 165.0
   24.0 0.0 #x49D0FFFF)
  (let ([enm (find-spellcaster)])
	(when (and enm (= 7 (bossinfo-active-spell-id (enm-extras enm))))
	  (let ([x 452.0] [y 205.0]
			[steaks (unbox doremi-sp2-steaks-collected)])
		(draw-sprite textures 'steak x y -1)
		(raylib:draw-text-ex
		 (fontbundle-bubblegum24 fonts)
		 ;; todo: load and use unicode multiply symbol
		 (format "x ~2,'0d" steaks)
		 (fl+ x 16.0) (fl- y 12.0) 24.0 0.0
		 (cond
		  [(and (fx< steaks 3) (fx< (fxmod frames 10) 5)) #xdc143cff]
		  [else -1])))))
  
  (when (is-replay)
	(raylib:draw-text-ex
	 (fontbundle-bubblegum24 fonts)
	 "REPLAY"
	 440.0 225.0
	 24.0 0.0 red)
	(let ([get-color
		   (λ (key)
			 (if (enum-set-member? key level-pressed-input-for-display)
				 selected-base-color
				 #x606060ff))])
	  (raylib:draw-rectangle-rec
	   440.0 280.0 24.0 24.0
	   (get-color (vkey left)))
	  (raylib:draw-rectangle-rec
	   466.0 280.0 24.0 24.0
	   (get-color (vkey down)))
	  (raylib:draw-rectangle-rec
	   466.0 254.0 24.0 24.0
	   (get-color (vkey up)))
	  (raylib:draw-rectangle-rec
	   492.0 280.0 24.0 24.0
	   (get-color (vkey right)))
	  (raylib:draw-rectangle-rec
	   532.0 280.0 24.0 24.0
	   (get-color (vkey focus)))
	  (raylib:draw-rectangle-rec
	   558.0 280.0 24.0 24.0
	   (get-color (vkey shoot)))
	  (raylib:draw-rectangle-rec
	   584.0 280.0 24.0 24.0
	   (get-color (vkey bomb)))))

  (when-let ([spellcaster (find-spellcaster)])
	(draw-boss-portrait spellcaster textures))
  ;; this is kinda dumb but whatever
  (let-values ([(doremi hazuki aiko) (find-bosses)]
			   [(nth-boss) 0])
	(when doremi
	  (draw-boss-hud nth-boss doremi textures fonts)
	  (set! nth-boss (add1 nth-boss)))
	(when hazuki
	  (draw-boss-hud nth-boss hazuki textures fonts)
	  (set! nth-boss (add1 nth-boss)))
	(when aiko
	  (draw-boss-hud nth-boss aiko textures fonts)))

  (let* ([start-x 490.0]
		 [y 78.0]
		 [whole-lives (floor life-stock)]
		 ;; will always be 0, 1, or 2
		 [fractional-lives (* 3 (- life-stock whole-lives))])
	(do [(i 0 (add1 i))]
		[(>= i whole-lives)]
	  (draw-sprite textures 'life-full (+ start-x (* 16.0 i)) y -1))
	(cond
	 [(fx= fractional-lives 1)
	  (draw-sprite textures 'life-third
				   (+ start-x (* 16.0 whole-lives)) y -1)]
	 [(fx= fractional-lives 2)
	  (draw-sprite textures 'life-two-thirds
				   (+ start-x (* 16.0 whole-lives)) y -1)]))

  (let* ([start-x 490.0]
		 [y 107.0]
		 [whole-bombs (floor bomb-stock)]
		 ;; will always be 0, 1, or 2
		 [fractional-bombs (* 3 (- bomb-stock whole-bombs))])
	(do [(i 0 (add1 i))]
		[(>= i whole-bombs)]
	  (draw-sprite textures 'bomb-full (+ start-x (* 16.0 i)) y -1))
	(cond
	 [(fx= fractional-bombs 1)
	  (draw-sprite textures 'bomb-third
				   (+ start-x (* 16.0 whole-bombs)) y -1)]
	 [(fx= fractional-bombs 2)
	  (draw-sprite textures 'bomb-two-thirds
				   (+ start-x (* 16.0 whole-bombs)) y -1)]))

  (raylib:draw-texture-pro-fix
   (txbundle-logo-square textures)
   0 0 250 250
   (make-rectangle 465.5 310.0 125.0 125.0)
   v2zero 0.0 -1)
  (when show-hitboxes
	(raylib:draw-text (format "SPLED: ~d of [0, ~d]" spline-editor-selected-position
							  (sub1 (vlen spline-editor-positions)))
					  440 225 18 -1)
	(raylib:draw-text (format "CHAP: ~d / GOTO: ~d" current-chapter chapter-select)
					  440 250 18 -1)
	(raylib:draw-text (format "FRAME: ~d" frames)
					  440 275 18 -1)
	(raylib:draw-text (format "MISC: ~d / PART: ~d"
							  (vector-popcnt live-misc-ents)
							  (vector-popcnt live-particles))
					  440 300 18 -1)
	(raylib:draw-text (format "ENM: ~d" (vector-popcnt live-enm))
					  440 325 18 -1)
	(raylib:draw-text (format "BLT: ~d / LFT: ~d"
							  (vector-popcnt live-bullets)
							  (fx1- (stage-ctx-next-bullet-id current-stage-ctx)))
					  440 350 18 -1)
	(raylib:draw-text (format "TASK: ~d" (task-count))
					  440 375 18 -1)
	(raylib:draw-text (format "X: ~,2f / Y: ~,2f" player-x player-y)
					  440 400 18 -1)
	(raylib:draw-text (format "MEM: ~,2f MiB"
							  (/ (bytes-allocated)
								 (* 1024.0 1024.0)))
					  440 425 18 -1))
  (raylib:draw-text (format "FT: ~,5f ms" (fl* 1000.0 frame-time-ema))
					440 450 18 -1)

  (when-let ([d (stage-ctx-dialogue current-stage-ctx)])
	(draw-dialogue textures fonts d)
	(draw-boss-titlecards textures fonts)))

(define bg1-scroll 0.0)
(define bg2-scroll 0.0)
(define bg3-scroll 0.0)
(define (background-acceleration frames)
  (define (vslow)
	(values 0.3 0.8 1.2))
  (define (slow)
	(values 0.5 0.9 1.3))
  (define (fast)
	(values 1.6 1.7 2.0))
  (define (lerpvals from to progress)
	(define-values (from1 from2 from3) (from))
	(define-values (to1 to2 to3) (to))
	(values (lerp from1 to1 progress)
			(lerp from2 to2 progress)
			(lerp from3 to3 progress)))
  ;; todo: make this more data driven
  (cond
   [(fx< frames 3250)
	(slow)]
   [(fx< 3250 frames 3600)
	(let ([progress (/ (fx- frames 3250)
					   (fx- 3600 3250))])
	  (lerpvals slow fast progress))]
   [(fx< 3600 frames 5500)
	(fast)]
   [(fx< 5500 frames 6300)
	(let ([progress (/ (fx- frames 5500)
					   (fx- 6300 5500))])
	  (lerpvals fast slow progress))]
   [(fx< 6300 frames 9000)
	(slow)]
   [(fx< 9000 frames 9500)
	(let ([progress (/ (fx- frames 9000)
					   (fx- 9500 9000))])
	  (lerpvals slow fast progress))]
   [(fx< 9500 frames 11070)
	(fast)]
   [(fx< 11070 frames 11550)
	(vslow)]
   [(fx< 11550 frames 11760)
	(let ([progress (ease-in-quad (/ (fx- frames 11550)
									 (fx- 11760 11550)))])
	  (lerpvals vslow fast progress))]
   [(fx< 11760 frames 12800)
	(fast)]
   [(fx< 12800 frames 13200)
	(let ([progress (/ (fx- frames 12800)
					   (fx- 13200 12800))])
	  (lerpvals fast slow progress))]
   [else (slow)]))

(define bullet-cc (make-cost-center))
(define miscent-cc (make-cost-center))

(define (render-spell-background textures id elapsed)
  (define max-alpha #xc0)
  (define alpha
	(if (fx> elapsed 60)
		max-alpha
		(eround (lerp 0 max-alpha (/ elapsed 60)))))
  (define tex
	(case id
	  [(group) (txbundle-spellbg-group textures)]
	  [(doremi) (txbundle-spellbg-doremi textures)]
	  [(hazuki) (txbundle-spellbg-hazuki textures)]
	  [(aiko) (txbundle-spellbg-aiko textures)]))
  (define width (raylib:texture-width tex))
  (define height (raylib:texture-height tex))
  (define scale
	(case id
	  [(group) (fl/ 1.0 1.8)]
	  [(doremi) (fl/ 1.0 1.7)]
	  [(hazuki) (fl/ 1.0 1.15)]
	  [(aiko) (fl/ 1.0 1.75)]))
  (let* ([scaledw (fl* (fx2fl width) scale)]
		 [scaledh (fl* (fx2fl height) scale)]
		 [dest (make-rectangle
				(fl/ scaledw -2.0) (fl/ scaledh -2.0)
				scaledw scaledh)]
		 [finalx (+ (/ scaledw -2.0) playfield-render-offset-x)]
		 [finaly (+ 180.0
					(/ scaledh -2.0)
					playfield-render-offset-y)])
	(raylib:with-matrix
	 (raylib:translatef
	  (fl- finalx (rectangle-x dest))
	  (fl- finaly (rectangle-y dest))
	  0.0)
	 (raylib:rotatef (flmod (fl/ (fx2fl frames) 2.0) 360.0) 0.0 0.0 1.0)
	 (raylib:draw-texture-pro-fix
	  tex 0 0 width height dest v2zero 0.0
	  (fxlogior #xc0c0c000 alpha)))))

(define background-draw-bounds
  ;; x is integer multiple of texture width to prevent stretching
  ;; y isn't but the stretching isn't too noticeable so it's ok
  (make-rectangle 0.0 0.0 512.0 480.0))

(define (do-render-game textures fonts)
  (define-values (offsetx offsety)
	(if (fxzero? screenshake)
		(values 0.0 0.0)
		(let ([x (roll visual-rng)] ;; deterministic eval order
			  [y (roll visual-rng)])
		  (values (fl* 40.0 x) (fl* 40.0 y)))))
  (raylib:clear-background #x000000ff) ;;#x42024aff) ;; todo: some variability :D
  (unless (paused?)
	(let-values ([(bg1-vel bg2-vel bg3-vel) (background-acceleration frames)])
	  (set! bg1-scroll (fl- bg1-scroll bg1-vel))
	  (set! bg2-scroll (fl- bg2-scroll bg2-vel))
	  (set! bg3-scroll (fl- bg3-scroll bg3-vel))))
  (raylib:draw-texture-pro (txbundle-bg1 textures)
						   (make-rectangle 0.0 bg1-scroll 256.0 224.0)
						   background-draw-bounds
						   v2zero 0.0 #xffffffb0)
  (raylib:draw-texture-pro (txbundle-bg2 textures)
						   (make-rectangle 0.0 bg2-scroll 256.0 224.0)
						   background-draw-bounds
						   v2zero 0.0 #xffffffb0)
  (raylib:draw-texture-pro (txbundle-bg3 textures)
						   (make-rectangle 0.0 bg3-scroll 256.0 224.0)
						   background-draw-bounds
						   v2zero 0.0 #xffffffb0)
  (when (fxpositive? screenshake)
	(raylib:push-matrix)
	(raylib:translatef offsetx offsety 0.0))
  (let ([enm (find-spellcaster)])
	(when enm
	  (let* ([bossinfo (enm-extras enm)]
			 [bgid (spell-descriptor-bgid
					(vnth spells (bossinfo-active-spell-id bossinfo)))]
			 [elapsed (bossinfo-elapsed-frames bossinfo)])
		(when bgid
		  (render-spell-background textures bgid elapsed)))))

  (when show-hitboxes
	(raylib:draw-line (+ playfield-render-offset-x playfield-min-x)
					  (+ playfield-render-offset-y poc-y)
					  (+ playfield-render-offset-x playfield-max-x)
					  (+ playfield-render-offset-y poc-y)
					  -1))

  (let ([sorted-bullets (stage-ctx-sorted-bullets current-stage-ctx)])
    (fxvector-sort-for-bullet-render!
	 (namedλ bullet-comparator (ai bi)
			 (define a (vnth live-bullets ai))
			 (define b (vnth live-bullets bi))
			 (cond
			  [(not a) b] ;; #f < truthy
			  [(not b) #f] ;; truthy not< #f
			  [else
			   (let ([rpa (bullet-render-priority a)]
					 [rpb (bullet-render-priority b)])
				 (if (fx= rpa rpb)
					 (fx< (bullet-id a) (bullet-id b))
					 (fx< rpa rpb)))]))
	 sorted-bullets)
	;; lasers go under enemies, all other bullets on top
	(draw-lasers textures sorted-bullets)
	(draw-enemies textures)
	(draw-player textures)
	(draw-misc-ents-except-steak textures)
	(draw-bullets textures sorted-bullets)
	(draw-steaks textures))
  (draw-particles textures fonts)

  ;; focus sigil. Done here after the bullets because we want the player hitbox
  ;; to render on top of big bullets like bubbles, and ryannlib has the hitbox and
  ;; focus sigil combined in one texture. We should consider separating the two and
  ;; drawing them separately, because having the sigil show up on top of bullets too
  ;; is kinda weird.
  (let-values ([(render-player-x render-player-y)
				(get-player-render-pos)]
			   [(focus-sigil-strength) (/ focus-frames max-focus-frames)])
	(when (> focus-sigil-strength 0)
	  (raylib:with-matrix
	   (raylib:translatef render-player-x render-player-y 0.0) ;; move to where we are
	   (raylib:rotatef (mod frames 360.0) 0.0 0.0 1.0) ;; spin
	   (draw-sprite textures 'focus-sigil
					0.0 0.0 ;; manually translated to final position above
					(override-alpha -1 (eround (* 255 focus-sigil-strength)))))))

  (when (fxpositive? bombing)
	(draw-bomb))

  (when (fxpositive? screenshake)
	(raylib:pop-matrix))

  (draw-hud textures fonts)

  (let* ([render-positions (vector-map
						   (λ (p) (v2+ p playfield-render-offset))
						   spline-editor-positions)]
		 [one-render-position (fx= 1 (vlen render-positions))])
	(when (not (zero? (vlen render-positions)))
	  (raylib:draw-spline-bezier-cubic
	   (truncate-to-whole-spline render-positions) 5.0 red))
	(vector-for-each-indexed
	 (λ (i p)
	   (when p
		 (raylib:draw-circle-v (v2x p) (v2y p) 10.0
							   (if (= i spline-editor-selected-position)
								   #x006400ff
								   green))
		 (raylib:draw-text
		  (if (and (fxzero? i) one-render-position)
			  (format "~d ~d ~,2f"
					  (eround (v2x (vnth spline-editor-positions i)))
					  (eround (v2y (vnth spline-editor-positions i)))
					  (sqrt (distsq (v2x (vnth spline-editor-positions i))
								    (v2y (vnth spline-editor-positions i))
									player-x player-y)))
			  (format "~d: ~d ~d"
				  i
				  (eround (v2x (vnth spline-editor-positions i)))
				  (eround (v2y (vnth spline-editor-positions i)))))
		  (eround (v2x p)) (eround (v2y p)) 10 -1)))
	 render-positions)
	(when one-render-position
	  (raylib:draw-line
	   (+ playfield-render-offset-x
		  (eround (v2x (vnth spline-editor-positions 0))))
	   (+ playfield-render-offset-y
		  (eround (v2y (vnth spline-editor-positions 0))))
	   (+ (eround player-x) playfield-render-offset-x)
	   (+ (eround player-y) playfield-render-offset-y)
	   -1))))

(define (do-render-all textures fonts)
  (when current-stage-ctx
	(do-render-game textures fonts))
  (unless (null? gui-stack)
	(let ([top (car gui-stack)])
	  ((gui-render top) top textures fonts))))

(define (render-all render-texture render-texture-inner textures fonts)
  (refresh-render-target-scaling render-texture-inner)
  (raylib:begin-texture-mode render-texture)
  (raylib:clear-background #x000000ff)
  (do-render-all textures fonts)
  (raylib:end-texture-mode)

  (raylib:begin-drawing)
  (raylib:clear-background #x000000ff)
  (raylib:draw-texture-pro-fix
   render-texture-inner
   ;; why negative height?
   ;; raylib is origin-at-top-left, and all our code from before render targets
   ;; started being used assumes that. However, opengl is origin-at-bottom-left,
   ;; so drawing to a render target then immediately blitting that to the
   ;; framebuffer results in an inverted image. Supplying a negative height
   ;; here flips it again to correct for that. It's unfortunate that in
   ;; trying to paper over an OpenGL design choice, Raylib actually introduces
   ;; another mismatch.
   0 0 640 -480
   (draw-bounds (assqdr 'window-mode config)) v2zero 0.0 -1)
  (raylib:end-drawing))

(include "stage.ss")
(include "boss.ss")

(define (reset-to chapter)
  ;; we do it like this instead of putting the functions directly in an
  ;; alist/vector because otherwise we don't pick up live reloads
  (define-values (func timestamp)
	(case chapter
	  [(0) (values chapter0 0)] [(1) (values chapter1 870)]
	  [(2) (values chapter2 1645)] [(3) (values chapter3 2425)]
	  [(4) (values chapter4 3500)] [(5) (values chapter5 5200)]
	  [(6) (values chapter6 6339)] [(7) (values chapter7 6725)]
	  [(8) (values chapter8 7497)] [(9) (values chapter9 8284)]
	  [(10) (values chapter10 9392)] [(11) (values chapter11 10960)]
	  [(12) (values chapter12 11785)] [(13) (values chapter13 13000)]
	  [(14) (values group-non1 14000)] [(15) (values group-sp1 14000)]
	  [(16) (values doremi-non1 14000)] [(17) (values doremi-sp1 14000)]
	  [(18) (values hazuki-non1 14000)] [(19) (values hazuki-sp1 14000)]
	  [(20) (values aiko-non1 14000)] [(21) (values aiko-sp1 14000)]
	  [(22) (values group-non2 14000)] [(23) (values group-sp2 14000)]
	  [(24) (values doremi-non2 14000)] [(25) (values doremi-sp2 14000)]
	  [(26) (values hazuki-non2 14000)] [(27) (values hazuki-sp2 14000)]
	  [(28) (values aiko-non2 14000)] [(29) (values aiko-sp2 14000)]
	  [(30) (values group-sp3 14000)] [(31) (values group-sp4 14000)]))
  (vector-fill! live-bullets #f)
  (vector-fill! live-enm #f)
  (vector-fill! live-misc-ents #f)
  (vector-fill! live-particles #f)
  (stage-ctx-dialogue-set! current-stage-ctx #f)
  (kill-all-tasks)
  (set! frames timestamp)
  ;; dirty hack...resets the music volume from when the boss music was fading out
  ;; this is the prod path too since starting a game/replay calls (reset-to 0).
  (update-music-volumes)
  (if (< chapter 14)
	  (begin
		(spawn-task "stage driver" func (constantly #t))
		(play-music (musbundle-ojamajo-carnival music))
		(raylib:seek-music-stream current-music
								  (inexact (/ frames 60.0))))
	  (let* ([to-pop
			  (cond
			   [(= chapter 14) 0]
			   [(< chapter 30)
				;; simple alternating spells/nons, so can use math to calc
				(fxdiv (- chapter 15) 2)]
			   [(= chapter 30) 7]
			   [(= chapter 31) 8])]
			 [bars (vector-pop (base-healthbars) to-pop)])
		(case chapter
		  ;; requires all three
		  [(14 15 16 23 24 31)
		   (let* ([doremi (spawn-enemy 'boss-doremi
									   middle-boss-x middle-boss-y
									   500 values '() (constantly #f))]
				  [hazuki (spawn-enemy 'boss-hazuki
									   left-boss-x left-boss-y
									   500 values '() (constantly #f))]
				  [aiko (spawn-enemy 'boss-aiko
									   right-boss-x right-boss-y
									   500 values '() (constantly #f))]
				  [bossinfo (blank-doremi-bossinfo)])
			 (bossinfo-healthbars-set! bossinfo bars)
			 (enm-extras-set! doremi bossinfo)
			 (enm-extras-set! hazuki (blank-hazuki-bossinfo))
			 (enm-extras-set! aiko (blank-aiko-bossinfo))
			 (spawn-task "stage driver"
			   (λ (task)
				 (func task doremi hazuki aiko))
			   (constantly #t)))]
		  ;; requires doremi
		  [(17 18 25 26)
		   (let* ([doremi (spawn-enemy 'boss-doremi
									   middle-boss-x middle-boss-y
									   500 values '() (constantly #f))]
				  [bossinfo (blank-doremi-bossinfo)])
			 (bossinfo-healthbars-set! bossinfo bars)
			 (enm-extras-set! doremi bossinfo)
			 (spawn-task "stage driver"
			   (λ (task)
				 (func task doremi))
			   (constantly #t)))]
		  ;; requires hazuki
		  [(19 20 27 28)
		   (let* ([hazuki (spawn-enemy 'boss-hazuki
									   middle-boss-x middle-boss-y
									   500 values '() (constantly #f))]
				  [bossinfo (blank-hazuki-bossinfo)])
			 (bossinfo-healthbars-set! bossinfo bars)
			 (enm-extras-set! hazuki bossinfo)
			 (spawn-task "stage driver"
			   (λ (task)
				 (func task hazuki))
			   (constantly #t)))]
		  ;; requires aiko
		  [(21 22 29 30)
		   (let* ([aiko (spawn-enemy 'boss-aiko
									 middle-boss-x middle-boss-y
									 500 values '() (constantly #f))]
				  [bossinfo (blank-aiko-bossinfo)])
			 (bossinfo-healthbars-set! bossinfo bars)
			 (enm-extras-set! aiko bossinfo)
			 (spawn-task "stage driver"
			   (λ (task)
				 (func task aiko))
			   (constantly #t)))])
		(play-music (musbundle-naisho-yo-ojamajo music)))))

(define (tick-game)
  (unless (paused?)
	(handle-dialogue-autoadvance)
	(tick-player)
	(vector-for-each
	 despawn-out-of-bound-bullet
	 live-bullets)
	(pretick-enemies)
	(run-tasks)
	(posttick-enemies)
	(tick-misc-ents)
	(tick-particles)
	(process-collisions)
	(when (fxpositive? screenshake)
	  (set! screenshake (fx1- screenshake)))))

(define frame-time-factor 0.8)
(define frame-time-ema 0.0)
(define (main)
  (define window-name (format "Ojamajo Gensou ~~ Magical Stage ~a" (game-version)))
  (define _ (set! config (read-config)))
  (define-values (width height)
	(window-mode-case (assqdr 'window-mode config)
	  [(borderless w640x480) (values 640 480)]
	  [(w960x720) (values 960 720)]
	  [(w1280x960) (values 1280 960)]
	  [(w1440x1080) (values 1440 1080)]
	  [else (error 'main "Invalid window mode, check config.dat")]))
  (raylib:init-window width height window-name)
  (raylib:set-trace-log-level 4) ;; WARNING or above
  (when (eq? (window-mode borderless) (assqdr 'window-mode config))
	(raylib:toggle-borderless-windowed))
  (let ([icon (raylib:load-image "assets/img/icon.png")])
	(raylib:set-window-icon icon)
	(raylib:unload-image icon))
  (raylib:set-target-fps 60)
  (raylib:set-exit-key 0)
  (refresh-keybindings)
  (refresh-padmappings)
  (raylib:init-audio-device)
  (load-music)
  (load-sfx)
  (set! play-data (load-play-data))

  (let* ([textures (load-textures)]
		 [fonts (load-fonts)]
		 [render-texture (txbundle-render-target textures)]
		 [render-texture-inner (raylib:render-texture-inner render-texture)])
	(replace-gui (mk-title-gui))
	(play-music (musbundle-ojamajo-wa-koko-ni-iru music))
	(dynamic-wind
	  (thunk #f)
	  (thunk
	   (do [] [(or (raylib:window-should-close) want-quit)]
		 (handle-input)
		 (when current-music
		   (raylib:update-music-stream current-music))
		 (for-each
		  (λ (g) ((gui-tick g) g))
		  (reverse gui-stack))
		 (when current-stage-ctx
		   (tick-game))
		 (render-all render-texture render-texture-inner textures fonts)
		 (when (and current-stage-ctx (not (paused?)))
		   (set! frames (fx1+ frames)))
		 (set! true-frames (fx1+ true-frames))
		 (let ([ft (raylib:get-frame-time)])
		   (set! frame-time-ema
				 (fl+ (fl* frame-time-factor
						   ft)
					  (fl* (fl- 1.0 frame-time-factor)
						   frame-time-ema)))))
	   ;; if stage ctx is still alive here, player did alt+f4
	   ;; make sure to save the play time
	   (when (and current-stage-ctx (is-liveplay))
		 (update-play-time)))
	  (thunk
	   (unload-fonts fonts)
	   (unload-textures textures)
	   (unload-sfx)
	   (play-music #f)
	   (unload-music)
	   (raylib:close-audio-device)
	   (raylib:close-window)))))

(define (update-play-time)
  (unless (cheats-on?)
	(let ([pair (assq 'play-frames play-data)])
	  (set-cdr! pair (+ (cdr pair) frames)))
	(save-play-data play-data)))

(define (start-game)
  ;; update playtime if an existing game is already in progress, e.g.
  ;; if this was called from pause->restart
  (when current-stage-ctx
	(update-play-time))
  (unless (cheats-on?)
	(let ([pair (assq 'games-started play-data)])
	  (set-cdr! pair (add1 (cdr pair)))
	  (save-play-data play-data)))
  (set! current-stage-ctx (fresh-stage-ctx #f))
  (vector-fill! live-particles #f)
  (kill-all-tasks)
  (play-music #f)
  (play-music (musbundle-ojamajo-carnival music))
  (reset-to 0))

;; read the given replay file and return its records as a vector, or #f
;; if there was an error
(define (read-replay path)
  (guard (e [(condition? e) #f])
	(with-input-from-file path
	  (thunk
	   (when (> (file-length (current-input-port)) (* 10 1024 1024))
		 (error 'read-replay "Replay file exceeds 10 MiB"))
	   (read) ;; read and discard the score entry at the start
	   (let loop ([acc '()])
		 (let ([r (read)])
		   (if (eof-object? r)
			   (list->vector (reverse! acc))
			   (loop (cons r acc)))))))))

(define (start-replay records)
  (define first (vnth records 0))
  (assert (= 1 (vnth first 0)))
  (set! current-stage-ctx (fresh-stage-ctx records))
  (vector->pseudo-random-generator! game-rng (vnth first 4))
  (vector-fill! live-particles #f)
  (kill-all-tasks)
  ;; dirty hack...resets the music volume from when the boss music was fading out
  (update-music-volumes)
  (play-music #f)
  (play-music (musbundle-ojamajo-carnival music))
  (reset-to 0))

(define (debug-launch)
  (set! current-stage-ctx #f)
  (set! render-target-scaling-dirty #t)
  (replace-gui #f)
  (set! want-quit #f)
  (kill-all-tasks)
  (fork-thread main))

;; abuses the itemvalue particle to show debugging info
(define (debug-str x y dur str)
  (spawn-particle
   (particletype itemvalue)
   x y dur (cons #xf5f5f500 str)))

(define (print-stacktrace e)
  (define ins (inspect/object (condition-continuation e)))
  (define depth (ins 'depth))
  (display "Crash! Please report this to the developer.\n")
  (display "Bytes Allocated: ")
  (display (bytes-allocated))
  (newline)
  (display-condition e)
  (newline)
  (display "\nBacktrace:\n")
  (do [(i 0 (fx1+ i))]
	  [(fx= i depth)]
	(let* ([frame (ins 'link* i)]
		   [source-obj (frame 'source-object)])
	  (display (or ((frame 'code) 'name) "anonymous"))
	  (when source-obj
		(display " @ ")
		(display source-obj))
	  ;; todo: still maybe want the 'source, but truncated?
	  (newline))))

(define (prod-main)
  (guard (e [(continuation-condition? e)
			 (print-stacktrace e)])
	(format (current-output-port) "Running thdawn ~a" (game-version))
	(newline)
	(main)))

(scheme-start
 (λ _ (prod-main)))
