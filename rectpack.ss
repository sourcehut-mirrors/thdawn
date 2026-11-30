;; Copyright (C) 2026 Vincent Lee; GPL-3.0-or-later

;; Partial implementation of the rectpack2d algorithm
;; https://github.com/TeamHypersomnia/rectpack2D
;; Simplifications:
;; - No flipping allowed
;; - No binary search for minimal canvas size, just yes or no
;; - Only sort by area descending, don't try other comparators

(library (rectpack)
  (export pack-rects
		  (rename (rect-x packed-x))
		  (rename (rect-y packed-y)))
  (import (chezscheme))

  (define-record-type rect
	(fields x y w h)
	(sealed #t))

  ;; assumes candidate already checked for validity on caller side. returns #f (insert
  ;; failed) or list of rects (length 0-2) that candidate was split into. In the case of two
  ;; splits, the smaller split should be returned first so we can directly append it with
  ;; the candidate list in the outer loop. And in any non-#f return case, the candidate
  ;; should be marked invalid by the caller.
  (define (insert-and-split item candidate)
	(define free-w (fx- (rect-w candidate) (rect-w item)))
	(define free-h (fx- (rect-h candidate) (rect-h item)))
	(cond
	 ;; too small
	 [(or (fxnegative? free-w) (fxnegative? free-h)) #f]
	 ;; just right (both dims)
	 [(and (fxzero? free-w) (fxzero? free-h)) '()]
	 ;; just right width, create a split of remaining height
	 [(fxzero? free-w)
	  (list (cons
			 #t
			 (make-rect
			  (rect-x candidate) (fx+ (rect-y candidate) (rect-h item)) 
			  (rect-w candidate) free-h)))]
	 ;; just right height, create a split of remaining width
	 [(fxzero? free-h)
	  (list (cons
			 #t
			 (make-rect
			  (fx+ (rect-x candidate) (rect-w item)) (rect-y candidate)
			  free-w (rect-h candidate))))]
	 ;; split into two vertically
	 [(fx> free-w free-h)
	  (list
	   ;; little
	   (cons #t
			 (make-rect (rect-x candidate)
						(fx+ (rect-y candidate) (rect-h item))
						(rect-w item)
						free-h))
	   ;; big
	   (cons #t
			 (make-rect (fx+ (rect-x candidate) (rect-w item))
						(rect-y candidate)
						free-w
						(rect-h candidate))))]
	 ;; split into two horizontally
	 [else
	  (list
	   ;; little
	   (cons #t
			 (make-rect (fx+ (rect-x candidate) (rect-w item))
						(rect-y candidate)
						free-w
						(rect-h item)))
	   ;; big
	   (cons #t
			 (make-rect (rect-x candidate)
						(fx+ (rect-y candidate) (rect-h item))
						(rect-w candidate)
						free-h)))]))

  ;; returns (absolute-rect-where-inserted . new-empty-spaces), or #f if no space could hold it
  (define (insert-one rect empty-spaces)
	(let loop ([cur empty-spaces])
	  (cond
	   ;; no more candidates, fail
	   [(null? cur) #f]
	   ;; skip invalid
	   [(not (caar cur)) (loop (cdr cur))]
	   [else
		(let* ([cand (cdar cur)]
			   [result (insert-and-split rect (cdar cur))])
		  (if result
			  (begin
				;; invalidate successful candidate
				(set-car! (car cur) #f)
				;; calculate final absolute position and new empty-spaces
				(cons (make-rect (rect-x cand) (rect-y cand) (rect-w rect) (rect-h rect))
					  (append result empty-spaces)))
			  (loop (cdr cur))))])))

  ;; https://github.com/TeamHypersomnia/rectpack2D#insertion-algorithm
  ;; items: items to pack. We try to pack the items in the order provided.
  ;; get-size: A function from item to its dimensions as (values width height).
  ;; size: dimension S of the plane to pack into.
  ;; returns: list of pairs of each item along with its location in the packing as a rect (in arbitrary order), or #f if the packing failed
  (define (insert items get-size size)
	;; Instead of using a vector, which involves dealing with resizing, we just use a list
	;; of (valid . free space rect) and invalidate entries once used. Invalid entries are
	;; ignored by any further processing.
	(let loop ([cur items]
			   [result '()]
			   [empty-spaces (list (cons #t (make-rect 0 0 size size)))])
	  (if (null? cur)
		  result
		  (let*-values ([(item) (car cur)]
						[(w h) (get-size item)]
						[(res) (insert-one (make-rect 0 0 w h) empty-spaces)])
			(and res
				 (loop (cdr cur)
					   (cons (cons item (car res)) result)
					   (cdr res)))))))

  (define (pack-rects items get-size size)
	(insert (list-sort (lambda (a b)
						 (define-values (aw ah) (get-size a))
						 (define-values (bw bh) (get-size b))
						 (fx>= (fx* aw ah) (fx* bw bh))) items)
			get-size size))

  
  )
