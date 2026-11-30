;; Copyright (C) 2025 Vincent Lee; GPL-3.0-or-later
(define-record-type sebundle
  (fields
   spellcapture spelldeclare
   longcharge shortcharge
   enmdie bossdie
   playerdie playershoot
   shootsoft
   shoot0 shoot1 shoot2
   extend graze bell
   oldvwoopfast oldvwoopslow
   pause menuselect menuback
   timeout timeoutwarn item damage0 damage1
   dropbomb droplife
   laser damageresist laugh opshow ophide brasscharge drum
   spiritget focusfix release nice invalid)
  (sealed #t))
(define sounds #f)
(define (each-sound proc)
  (define rtd (record-type-descriptor sebundle))
  (define num-sounds (vlen (record-type-field-names rtd)))
  (when sounds
	(do [(i 0 (1+ i))]
		[(>= i num-sounds)]
	  (proc ((record-accessor rtd i) sounds)))))
(define (update-sound-volumes)
  (let ([vol-flt (inexact (/ (assqdr 'sfx-vol config) 100.0))]
		[shootsoft (and sounds (sebundle-shootsoft sounds))])
	(each-sound
	 (lambda (sound)
	   (raylib:set-sound-volume
		sound
		(if (eq? sound shootsoft) (fl* vol-flt 0.50) vol-flt))))))
(define (load-sfx)
  (set! sounds
		(apply
		 make-sebundle
		 (map (lambda (file) (raylib:load-sound (string-append "assets/sfx/" file)))
			  '("se_cardget.wav" "se_cat00.wav"
				"se_ch00.wav" "se_ch02.wav"
				"se_enep00.wav" "se_enep01.wav"
				"se_pldead00.wav" "se_plst00.wav"
				"se_tan00.wav" ;; todo: use load sound alias so we don't dupe this
				"se_tan00.wav" "se_tan01.wav" "se_tan02.wav"
				"se_extend.wav" "se_graze.wav" "se_kira00.wav"
				"se_power1.wav" "se_power2.wav"
				"se_pause.wav" "se_select00.wav" "se_cancel00.wav"
				"se_timeout.wav" "se_timeout2.wav"
				"se_item00.wav" "se_damage00.wav" "se_damage01.wav"
				"se_bonus2.wav" "se_bonus.wav"
				"se_old_lazer01.wav" "se_nodamage.wav" "se_fault.wav"
				"se_opshow.wav" "se_ophide.wav" "se_boon01.wav" "se_don00.wav"
				"se_lgodsget.wav" "se_focusfix.wav" "se_enep02.wav" "se_nice.wav"
				"se_invalid.wav"))))
  (update-sound-volumes))
(define (unload-sfx)
  (each-sound raylib:unload-sound)
  (set! sounds #f))
(define (increase-sound-volume)
  (define pair (assq 'sfx-vol config))
  (when (< (cdr pair) 100)
	(set-cdr! pair (+ (cdr pair) 5))
	(save-config config)
	(update-sound-volumes)))
(define (decrease-sound-volume)
  (define pair (assq 'sfx-vol config))
  (when (> (cdr pair) 0)
	(set-cdr! pair (- (cdr pair) 5))
	(save-config config)
	(update-sound-volumes)))

(define-record-type musbundle
  (fields
   ojamajo-wa-koko-ni-iru
   ojamajo-carnival
   naisho-yo-ojamajo
   naisho-yo-ojamajo-ending
   lupinasu-no-komoriuta-piano takaramono)
  (sealed #t))
(define music #f)
(define (each-music proc)
  (define rtd (record-type-descriptor musbundle))
  (define num-music (vlen (record-type-field-names rtd)))
  (when music
	(do [(i 0 (1+ i))]
		[(>= i num-music)]
	  (proc ((record-accessor rtd i) music)))))
(define (update-music-volumes)
  (let ([vol-flt (inexact (/ (assqdr 'music-vol config) 100.0))])
	(each-music (lambda (mus) (raylib:set-music-volume mus vol-flt)))))
(define (load-music)
  (set! music
		(apply
		 make-musbundle
		 (map (lambda (file)
				(raylib:load-music-stream (string-append "assets/bgm/" file)))
			  '("ojamajo_wa_kokoni_iru.mp3" "ojamajo_carnival.wav"
				"naisho_yo_loop.mp3" "naisho_yo_ending.mp3"
				"lupinasu_no_komoriuta_piano.mp3"
				"takaramono_tv.mp3"))))
  (update-music-volumes)
  (raylib:set-music-looping (musbundle-takaramono music) #f)
  (raylib:set-music-looping (musbundle-naisho-yo-ojamajo music) #f)
  (raylib:set-music-looping (musbundle-naisho-yo-ojamajo-ending music) #f))
(define (unload-music)
  (each-music raylib:unload-music-stream)
  (set! music #f))
(define (increase-music-volume)
  (define pair (assq 'music-vol config))
  (when (< (cdr pair) 100)
	(set-cdr! pair (+ (cdr pair) 5))
	(save-config config)
	(update-music-volumes)))
(define (decrease-music-volume)
  (define pair (assq 'music-vol config))
  (when (> (cdr pair) 0)
	(set-cdr! pair (- (cdr pair) 5))
	(save-config config)
	(update-music-volumes)))
(define current-music #f)
(define (play-music m)
  (when (not (eq? m current-music))
	(when current-music
	  (raylib:stop-music-stream current-music))
	(set! current-music m)
	(when m
	  (raylib:play-music-stream m))))

;; Represents an atlas stitched together from multiple images
(define-record-type atlas
  (fields
   ;; gpu texture used by this atlas
   texture
   ;; hashtable -> (x . y) location of that subimage in the atlas
   ;; keys are symbols computed by taking the basename of the original file and replacing underscores with dashes
   locations))
(define (load-atlas paths size)
  (import (rectpack))
  (define (idfor file)
	(->> (substring file 0 (- (string-length file) 4)) ;; take off .png
		 (string->list)
		 (map (λ (c) (if (eqv? c #\_) #\- c)))
		 (list->string)
		 (string->symbol)))
  (define (limg file)
	(raylib:load-image (string-append "assets/img/" file)))
  (define atlas-cpu (raylib:gen-image-color size size 0))
  (define locations (make-hashtable symbol-hash eq? (length paths)))
  (define images
	(map (λ (p) (cons (idfor p) (limg p))) paths))
  (define packing
	(pack-rects images (λ (pair)
						 (define img (cdr pair))
						 (values (raylib:image-width img) (raylib:image-height img)))
				size))
  (unless packing
	(error 'load-bullet-atlas "Unable to pack images into atlas"))
  (for-each
   (λ (entry)
	 (define item (car entry))
	 (define location (cdr entry))
	 (hashtable-set! locations (car item)
					 (cons (packed-x location) (packed-y location)))
	 (raylib:image-draw-image
	  atlas-cpu (cdr item) (packed-x location) (packed-y location) -1)
	 (raylib:unload-image (cdr item)))
   packing)
  (raylib:export-image atlas-cpu "debug_atlas.png")
  (let ([texture (raylib:load-texture-from-image atlas-cpu)])
	(raylib:unload-image atlas-cpu)
	(make-atlas texture locations)))

(define-record-type txbundle
  (fields
   render-target ;; render-texture
   bullet-atlas ;; atlas
   ;; everything else a texture
   reimu enemy1 hud
   misc item
   bullet1 bullet2 bullet3 bullet4 bullet5 bullet6
   bullet-music fireball
   bg1 bg2 bg3 bg4
   title1 title2 title4
   bulletcancel hint
   bullet-ball-huge
   laser1 laser2 laser3 laser4
   magicircle boss boss-flip boss-ui dialog-box wisp
   spellbg-aiko spellbg-group spellbg-doremi spellbg-hazuki
   bosstitle-flowers creditsbg titlecard
   portrait-reimu portrait-doremi portrait-hazuki portrait-aiko
   sprite-doremi sprite-hazuki sprite-aiko
   logo-square)
  (sealed #t))
(define (load-textures)
  (define (ltex file)
	(raylib:load-texture (string-append "assets/img/" file)))
  (define ret
	(apply make-txbundle
		   (raylib:load-render-texture 640 480)
		   (load-atlas '("bullet1.png" "bullet2.png" "bullet3.png"
						 "bullet4.png" "bullet5.png" "bullet6.png"
						 "bullet_music.png" "bullet_fireball.png"
						 "bullet_ball_huge.png") 1024)
		   (map ltex '("reimu.png"
					   "enemy1.png"
					   "ui_bg.png"
					   "misc.png" "item.png"
					   "bullet1.png" "bullet2.png" "bullet3.png"
					   "bullet4.png" "bullet5.png" "bullet6.png"
					   "bullet_music.png" "bullet_fireball.png"
					   "background_1.png" "background_2.png"
					   "background_3.png" "background_4.png"
					   "title_1.png" "title_2.png" "title_4.png"
					   "etbreak.png" "hint.png"
					   "bullet_ball_huge.png"
					   "laser1.png" "laser2.png" "laser3.png" "laser4.png"
					   "eff_magicsquare.png" "boss.png" "boss_rot.png"
					   "boss_ui.png" "dialog_box.png" "wisp.png"
					   "01_003.png" "01_006.png" "01_020.png" "01_035.png"
					   "flowers.png" "creditsbg.png"
					   "specialstage2.png"
					   "portrait_reimu.png" "portrait_doremi.png"
					   "portrait_hazuki.png" "portrait_aiko.png"
					   "sprite_doremi.png" "sprite_hazuki.png" "sprite_aiko.png"
					   "logo_square.png"))))
  (for-each
   (λ (txname)
	 (define tex (txname ret))
	 (raylib:gen-texture-mipmaps tex)
	 ;; RL_TEXTURE_MAG_FILTER, RL_TEXTURE_MIN_FILTER
	 ;; -> RL_TEXTURE_FILTER_NEAREST_MIP_LINEAR
	 (raylib:set-texture-parameter tex #x2800 #x2702)
	 (raylib:set-texture-parameter tex #x2801 #x2702))
   (list txbundle-portrait-reimu txbundle-portrait-doremi
		 txbundle-portrait-hazuki txbundle-portrait-aiko))
  ret)

(define (unload-textures textures)
  (define rtd (record-type-descriptor txbundle))
  (define num-textures (vlen (record-type-field-names rtd)))
  (raylib:unload-render-texture (txbundle-render-target textures))
  (raylib:unload-texture (atlas-texture (txbundle-bullet-atlas textures)))
  (do [(i 2 (1+ i))] ;; skip non-textures
	  [(>= i num-textures)]
	(raylib:unload-texture ((record-accessor rtd i) textures))))

(define-record-type fontbundle
  (fields
   bubblegum16
   bubblegum20
   bubblegum24
   bubblegum32
   bubblegum40
   cabin16
   cabin18
   cabin20
   cabin24
   sharetechmono15
   sharetechmono20
   sharetechmono30
   sharetechmono40)
  (sealed #t))
(define (load-fonts)
  (make-fontbundle
   (raylib:load-font-ex "assets/font/BubblegumSans-Regular.ttf" 16)
   (raylib:load-font-ex "assets/font/BubblegumSans-Regular.ttf" 20)
   (raylib:load-font-ex "assets/font/BubblegumSans-Regular.ttf" 24)
   (raylib:load-font-ex "assets/font/BubblegumSans-Regular.ttf" 32)
   (raylib:load-font-ex "assets/font/BubblegumSans-Regular.ttf" 40)
   (raylib:load-font-ex "assets/font/Cabin-Regular.ttf" 16)
   (raylib:load-font-ex "assets/font/Cabin-Regular.ttf" 18)
   (raylib:load-font-ex "assets/font/Cabin-Regular.ttf" 20)
   (raylib:load-font-ex "assets/font/Cabin-Regular.ttf" 24)
   (raylib:load-font-ex "assets/font/ShareTechMono-Regular.ttf" 15)
   (raylib:load-font-ex "assets/font/ShareTechMono-Regular.ttf" 20)
   (raylib:load-font-ex "assets/font/ShareTechMono-Regular.ttf" 30)
   (raylib:load-font-ex "assets/font/ShareTechMono-Regular.ttf" 40)))
(define (unload-fonts fonts)
  (define rtd (record-type-descriptor fontbundle))
  (define num-fonts (vlen (record-type-field-names rtd)))
  (do [(i 0 (1+ i))]
	  [(>= i num-fonts)]
	(raylib:unload-font ((record-accessor rtd i) fonts))))
