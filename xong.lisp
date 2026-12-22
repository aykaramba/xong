(defpackage #:xong
            (:use #:cl #:sketch)
            (:export #:xong)
            ) ; defpackage

(in-package #:xong)

;; game window helpers
;;;;;;;;;;;;;;;;;;;;;;

;; Return T if SDL2's background rendering thread and message channel are still running.
(defun sdl-thread-alive-p ()
       (and sdl2::*main-thread-channel*
            sdl2::*the-main-thread*
            (bt:thread-alive-p sdl2::*the-main-thread*)
            )) ; defun

;; Return T if *window* exists and is still registered as an open SDL2 window.
(defun window-open-p ()
       (and *window*
            (member *window* (kit.sdl2::all-windows))
            )) ; defun

;; Safely return the running xong instance, or reset SDL2 and open a fresh window if needed.
(defun new ()
  "Return the running game, or start one if no xong window is open."
  ;; If the SDL2 thread died after a crash or close, clear stale globals and re-init SDL2.
           (unless (sdl-thread-alive-p)
                   (setf sdl2::*main-thread-channel* nil
                         sdl2::*the-main-thread* nil
                         sdl2::*lisp-message-event* nil
                         kit.sdl2::*started* nil
                         ) ; setf
                   (clrhash kit.sdl2::*all-windows*)
                   (clrhash kit.sdl2::*idle-render-windows*)
                   (sdl2:init :everything)
                   ) ; unless
           ;; Reuse the active window if open; otherwise create a new sketch instance and store its window.
           (if (window-open-p)
               *game*
               (progn (setf *game* (make-instance 'xong)
                            *window* (sketch::sketch-%window *game*)
                            ) ; setf
                      *game*)
               )) ; defun


;; data structures
;;;;;;;;;;;;;;;;;;

(defstruct paddle
           (x *paddle-position-x*)
           (y *paddle-position-y*)
           (w *paddle-width*)
           (h *paddle-height*)
           ) ; def

(defstruct brick 
           (x *brick-position-x*)
           (y *brick-position-y*)
           (w *brick-width*)
           (h *brick-height*)
           (alive *brick-alive*)           
           ) ; def

;; variables
;;;;;;;;;;;;

;; sketch
(defvar *window* nil)
(defvar *game* nil)

;; ball
(defparameter *ball-radius*     nil)
(defparameter *ball-diameter*   nil) ; to help us easily test ball position
(defparameter *ball-velocity-x* nil)
(defparameter *ball-velocity-y* nil)
(defparameter *ball-position-x* nil)
(defparameter *ball-position-y* nil)
(defparameter *ball-state*      nil) ; nil == waiting, t => inp

;; paddle
(defparameter *paddle* nil)
(defparameter *paddle-position-x* nil)
(defparameter *paddle-position-y* nil)
(defparameter *paddle-width* nil)
(defparameter *paddle-height* nil)

;; bricks
(defparameter *bricks* nil)
(defparameter *brick-position-x* nil)
(defparameter *brick-position-y* nil)
(defparameter *brick-width* nil)
(defparameter *brick-height* nil)
(defparameter *brick-alive* nil)

;; game
(defparameter *mode* nil) 
(defparameter *score* nil)
(defparameter *lives* nil)

;; resources
(defparameter *font* (relative-path "fonts/PressStart2P-Regular.ttf" 'xong))

;; helpers
(defun setvar ()
       (setf *ball-radius* 10
             *ball-diameter* (* *ball-radius* 2)
             *ball-velocity-x* (nth (random 2) '(-10 10))
             *ball-velocity-y* -10
             *ball-position-x* (random 400)
             *ball-position-y* (random 800)
             *paddle-width* 100
             *paddle-height* 20
	     *paddle-position-x* 400
             *paddle-position-y* 750
             *paddle* (make-paddle) ; note: for defstruct, not defvar
             *bricks* (setf *bricks*
                            (loop for row from 0 below 3
                                  append (loop for col from 0 below 5
                                               collect (make-brick :x (+ 25 (* col 70))
                                                                   :y (+ 80 (* row 30))
                                                                   :w 60
                                                                   :h 20
                                                                   :alive t
                                                                   )))) ; setf
             )) ; defun

(setvar)


(defun check-box-collision (target)
       (let* (
               (box-left (etypecase target
                                    (paddle (paddle-x target))
                                    (brick  (brick-x target))))
               (box-right (+ box-left (etypecase target
                                                 (paddle (paddle-w target))
                                                 (brick  (brick-w target)))))
               (box-top (etypecase target
                                   (paddle (paddle-y target))
                                   (brick (brick-y target))))
               (box-bottom (+ box-top (etypecase target
                                       (paddle (paddle-h target))
                                       (brick  (brick-h target))))) 
              
               (ball-left   (- *ball-position-x* *ball-radius*) )
               (ball-right  (+ *ball-position-x* *ball-radius*) )
               (ball-top    (- *ball-position-y* *ball-radius*) )
               (ball-bottom (+ *ball-position-y* *ball-radius*) )
             )

             (when (and (>= ball-right box-left )
                        (<= ball-left box-right)
                        (>= ball-bottom box-top)
                        (<= ball-top box-bottom)
                        )
                   (let* (
                           (overlap-top     (- ball-bottom box-top))
                           (overlap-bottom  (- box-bottom ball-top))
                           (overlap-left    (- ball-right box-left))
                           (overlap-right   (- box-right ball-left))
                           (smallest      (min overlap-top overlap-bottom overlap-left overlap-right))
                         )
                         (cond (
                                 (= smallest overlap-top)
                                 (setf *ball-velocity-y* (- (abs *ball-velocity-y*)))
                                 (setf *ball-position-y* (- box-top *ball-radius*))
                               )
                               (
                                 (= smallest overlap-bottom)
                                 (setf *ball-velocity-y* (abs *ball-velocity-y*))
                                 (setf *ball-position-y* (+ box-bottom *ball-radius*))
                               )
                               (
                                 (= smallest overlap-left)
                                 (setf *ball-velocity-x* (- (abs *ball-velocity-x*)))
                                 (setf *ball-position-x* (- box-left *ball-radius*))
                               )
                               (
                                 (= smallest overlap-right)
                                 (setf *ball-velocity-x* (abs *ball-velocity-x*))
                                 (setf *ball-position-x* (- box-right *ball-radius*))
                               )
                               ))))) ;; defun




(defsketch xong
           (
             (title "XONG")
             (width 400)
             (height 800)
             (paddle-left-x (- (/ width 2) (/ *paddle-width* 2)) ) ; inital value of box, center it
             (left nil)
             (right nil)
             (space nil)
           )
           ;; background
           (background +white+)
           ;; title
           (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) 
                      (text "XONG" 200 30))
           ;; debug info
           ;; (with-font (make-font :face (load-resource *font*) :color +red+ :size 24 :align :center) 
           ;;            (text (princ-to-string paddle-left-x) 200 70)
           ;;            (text (princ-to-string left) 200 100)
           ;;            (text (princ-to-string right) 200 130)
           ;;            (text (princ-to-string space) 200 160)
           ;;            (text (princ-to-string *ball-state*) 200 190)
           ;;            (text (princ-to-string *ball-position-y*) 200 220)
           ;;            ) ; with-font

           ;; 1. Paddle movement runs every frame unconditionally
           (cond (
                   (eql left t)
                   (setf paddle-left-x (max 0 (- paddle-left-x 5)))
                 )
                 (
                   (eql right t)
                   (setf paddle-left-x (min (- width *paddle-width*) (+ paddle-left-x 5)))
                 )
                 ) ;; cond

           ;; 2. Ball state & wall collisions
           (cond
                 ;; ball waiting on paddle
                 (
                    (eql *ball-state* nil)
                    (setf *ball-position-x* (+ paddle-left-x (/ *paddle-width* 2)))
                    (setf *ball-position-y* (- 760 *ball-diameter*))
                 )
                 
                 ;; ball in play
                 (
                    (eql *ball-state* t)
                    (setf *ball-position-x* (+ *ball-position-x* *ball-velocity-x*))
                    (setf *ball-position-y* (+ *ball-position-y* *ball-velocity-y*))
                  
                    ;; horizontal wall collisions
                    (cond (
                            (>= (+ *ball-position-x* *ball-radius*) width)
                            (setf *ball-velocity-x* (* *ball-velocity-x* -1))
                            (setf *ball-position-x* (- width *ball-radius*))
                          )
                          (
                            (<= (- *ball-position-x* *ball-radius*) 0)
                            (setf *ball-velocity-x* (* *ball-velocity-x* -1))
                            (setf *ball-position-x* *ball-radius*)
                          )
                          ) ; cond
                  
                     ;; vertical wall collisions
                     (cond (
                             (<= (- *ball-position-y* *ball-radius*) 0)
                             (setf *ball-velocity-y* (* *ball-velocity-y* -1))
                             (setf *ball-position-y* *ball-radius*)
                           )
                           (
                             (>= *ball-position-y* (+ height *ball-radius*))
                             (setf *ball-state* nil)
                             (setvar)
                           )
                           ) ; cond
                 )
                 ) ; cond
  
           ;; draw bricks
           (dolist (n *bricks*)
                   (with-pen (make-pen :stroke +black+ :fill +black+)
                             ;; draw only live bricks
                             (cond 
                                   (
                                     (eql t (brick-alive n)) ; if alive
                                     (rect (brick-x n) (brick-y n)  (brick-w n) (brick-h n)) ; render it
                                     (cond
                                           (
                                             (check-box-collision n) ;; check collision
                                             (setf (brick-alive n) nil)
                                           )
                                  
                                           ) ; cond
                                   )
                                   ) ; cond
                             ) ; with
                   ) ; dolist

  
           ;; line                                       
           (with-pen (make-pen :stroke +black+ :fill +black+) 
                     (line 0 760 400 760))
  
           ;; paddle
           (with-pen (make-pen :stroke +black+ :fill +black+) 
                     (rect paddle-left-x *paddle-position-y*  *paddle-width* *paddle-height*))
           (setf (paddle-x *paddle*) paddle-left-x) ; update paddle defstruct with new position
           (check-box-collision *paddle*) ; check paddle collision
  
           ;; ball
           (with-pen (make-pen :fill +gray+) 
                     (circle *ball-position-x* *ball-position-y*  *ball-radius*))
  
           ) ; defsketch


;; input
(defmethod kit.sdl2:mousemotion-event
           (
              (instance xong) timestamp button-mask x y xrel yrel
           )
           (
              declare (ignorable timestamp button-mask y xrel yrel) ; optional, just silences compiler errors
           )
           (
              with-slots (paddle-left-x width) instance (setf paddle-left-x (max 0 (min (- width *paddle-width*) x))) ; we only set paddle-left-x, if we needed both it would be (setf paddle-left-x x by y)
           )
           ) ; defmethod

(defmethod kit.sdl2:keyboard-event
           (
             (instance xong) state timestamp repeat-p keysym
           )
           (let (
                  (held (eq state :keydown))
                  (code (sdl2:scancode-value keysym))
                )
                (with-slots (left right space ) instance
                            (cond (
                                    (sdl2:scancode= code :scancode-left)  
                                    (setf left  held )
                                  )
                                  (
                                    (sdl2:scancode= code :scancode-right) 
                                    (setf right held)
                                  )
                                  
                                  (
                                   (sdl2:scancode= code :scancode-space) 
                                   (setf space held)
                                   (setf *ball-state* t)
                                   )
                                  )))) ; defmethod


