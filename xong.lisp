(defpackage #:xong
            (:use #:cl #:sketch)
            (:export #:start #:xong)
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
(defun start ()
  "Return the running game, or start one if no xong window is open."
           ;; set vars before we do anything
           (setvar)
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

;; window properties
(defvar *window-width* 400)
(defvar *window-height* 800)

;; input
(defvar *key-left-pressed* nil)
(defvar *key-right-pressed* nil)
(defvar *key-space-pressed* nil)

;; ball
(defvar *ball-radius*     nil)
(defvar *ball-diameter*   nil) ; to help us easily test ball position
(defvar *ball-velocity-x* nil)
(defvar *ball-velocity-y* nil)
(defvar *ball-position-x* nil)
(defvar *ball-position-y* nil)
(defvar *ball-state*      nil) ; nil == waiting, t => inp

;; paddle
(defvar *paddle* nil)
(defvar *paddle-x* nil)
(defvar *paddle-position-x* nil)
(defvar *paddle-position-y* nil)
(defvar *paddle-width* nil)
(defvar *paddle-height* nil)

;; bricks
(defvar *bricks* nil)
(defvar *brick-position-x* nil)
(defvar *brick-position-y* nil)
(defvar *brick-width* nil)
(defvar *brick-height* nil)
(defvar *brick-alive* nil)
(defvar *hovered-button* nil) ; :play, :quit, or nil

;; dynamic data
(defvar *mode* nil) ; keywords: cutscene, title, level-clear, playing
(defvar *score* nil)
(defvar *lives* nil)
(defvar *number-of-bricks* nil)

;; resources
(defvar *font* (relative-path "fonts/PressStart2P-Regular.ttf" 'xong))

;; helpers

(defun create-bricks-01 ()
       (loop for row from 0 below 3             
             append (loop for col from 0 below 5
                          do (incf *number-of-bricks*)
                          collect (make-brick :x (+ 25 (* col 70))
                                              :y (+ 80 (* row 30))
                                              :w 60
                                              :h 20
                                              :alive t
                                              ) ; make-brick
                          )) ; loop
       ) ; defun


(defun setvar ()
       (setf *mode* "playing"
             *ball-radius* 6
             *ball-diameter* (* *ball-radius* 2)
             *ball-velocity-x* (nth (random 2) '(-10 10))
             *ball-velocity-y* -10
             *key-left-pressed* nil
             *key-right-pressed* nil
             *key-space-pressed* nil
             *paddle-width* 100
             *paddle-height* 10
             *paddle-x* (- (/ 400 2) (/ *paddle-width* 2))
             *paddle-position-x* *window-width*
             *paddle-position-y* (- 760 *ball-diameter*)
             *paddle* (make-paddle) ; note: for defstruct, not defvar
             *ball-position-x* (+ *paddle-x* (/ *paddle-width* 2))
             *ball-position-y* (- *paddle-position-y* *ball-radius*)
             *number-of-bricks* 0
             *bricks* (create-bricks-01)
             )) ; defun

(defun check-box-collision (target)
       (let* ( ;; box variables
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
               ;; ball variables
               (ball-left   (- *ball-position-x* *ball-radius*) )
               (ball-right  (+ *ball-position-x* *ball-radius*) )
               (ball-top    (- *ball-position-y* *ball-radius*) )
               (ball-bottom (+ *ball-position-y* *ball-radius*) )
             )
             ;; ball testing - if alll of these tests are true
             (when (and (>= ball-right box-left )
                        (<= ball-left box-right)
                        (>= ball-bottom box-top)
                        (<= ball-top box-bottom)
                        )
                   ;; then test for pixel overlap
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
                                 (setf *ball-position-x* (+ box-right *ball-radius*))
                               )
                               )) ; let
                   t
                   ) ; when
         )) ; defun

(defun debug-info ()
       ;; debug info
       (with-font (make-font :face (load-resource *font*) :color +red+ :size 24 :align :center) 
                             ;; (text (princ-to-string *paddle-x*) 200 70)
                             ;; (text (princ-to-string *key-left-pressed*) 200 100)
                             ;; (text (princ-to-string *key-right-pressed*) 200 130)
                             ;; (text (princ-to-string space) 200 160)
                             ;; (text (princ-to-string *ball-state*) 200 190)
                             ;; (text (princ-to-string *ball-position-y*) 200 220)
                             ;; (text (princ-to-string *number-of-bricks*) 200 250)
                             (text (princ-to-string *mode*) 200 280)
                    ) ; with-font
       ) ; defun

(defun point-in-rect-p (px py rx ry rw rh)
       (and (>= px rx) 
            (<= px (+ rx rw))
            (>= py ry) 
            (<= py (+ ry rh))
            ) ; and
       ) ; defun

(defun cutscene-1 ()
  ;; Centered 300x200 semi-transparent overlay box on your 400x800 window
       (with-pen (make-pen :stroke +white+ :fill (rgb 0.0 0.0 0.0 0.75))
                 (rect 50 300 300 200))
                 (with-font (make-font :face (load-resource *font*) :color +white+ :size 20 :align :center)
                            (text "LEVEL CLEAR!" 200 340)
                            ) ; with-font
                 ;; Change text color dynamically when hovered
                 (with-font (make-font :face (load-resource *font*)
                                       :color (if (eq *hovered-button* :play) +yellow+ +white+)
                                       :size 20 :align :center)
                            (text "PLAY" 200 400)
                            ) ; with-font
                 (with-font (make-font :face (load-resource *font*)
                                       :color (if (eq *hovered-button* :quit) +yellow+ +white+)
                                       :size 20 :align :center)
                             (text "QUIT" 200 450)
                             ) ; with-font
                             
       ) ; defun


(defun game-mode ()
       (cond (
                (string= *mode* "level-clear") 
                (cutscene-1)
              
             )
             (
                (string= *mode* "playing")
                (update-and-draw-game)
              
             )
         
         
             ) ; case
  
       ) ;defun


(defun update-and-draw-game ()
       ;; background
       (background +white+)
       ;; title
       (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) 
                  (text "XONG" 200 30))

       ;; 1. Paddle movement runs every frame unconditionally
       (cond (
               (eql *key-left-pressed* t)
               (setf *paddle-x* (max 0 (- *paddle-x* 5)))
             )
             (
               (eql *key-right-pressed* t)
               (setf *paddle-x* (min (- *window-width* *paddle-width*) (+ *paddle-x* 5)))
             )
             ) ; cond
         
       ;; 2. Ball state & wall collisions
       (cond
             ;; ball waiting on paddle
             (
                (eql *ball-state* nil)
                (setf *ball-position-x* (+ *paddle-x* (/ *paddle-width* 2)))
                (setf *ball-position-y* (- 760 *ball-diameter*))
             )
                 
             ;; ball in play
             (
                (eql *ball-state* t)
                (setf *ball-position-x* (+ *ball-position-x* *ball-velocity-x*))
                (setf *ball-position-y* (+ *ball-position-y* *ball-velocity-y*))
                  
                ;; horizontal wall collisions
                (cond (
                         (>= (+ *ball-position-x* *ball-radius*) *window-width*)
                         (setf *ball-velocity-x* (* *ball-velocity-x* -1))
                         (setf *ball-position-x* (- *window-width* *ball-radius*))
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
                      (  ;; if the ball is below bottom window border
                         (>= *ball-position-y* (+ *window-height* *ball-radius*)) 
                         (setf *ball-state* nil) ; set ball state back to nil
                         (setvar) ; set all vars to nil
                         (setf *mode* "playing") ; set mode to playing for now. 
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
                                        (when (check-box-collision n) ; check collision
                                              (setf (brick-alive n) nil) ; on collision set brick live to nil
                                              (decf *number-of-bricks*) ; decrement the number of bricks variable

                                              ;; ---> number of bricks code here
                                              (when (zerop *number-of-bricks*)
                                                    (setf *mode* "level-clear"
                                                          *ball-state* nil
                                                          ) ; setf
                                                    ) ;when

                                              ) ; when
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
                 (rect *paddle-x* *paddle-position-y*  *paddle-width* *paddle-height*))
       (setf (paddle-x *paddle*) *paddle-x*) ; update paddle defstruct with new position
       (check-box-collision *paddle*) ; check paddle collision
  
       ;; ball
       (with-pen (make-pen :fill +gray+) 
                 (circle *ball-position-x* *ball-position-y*  *ball-radius*))

       ;; debug info
       ;; (debug-info)
       ) ; defun


(defsketch xong
           (
             (title "XONG")
             (width *window-width*)
             (height *window-height*)
           )
           (game-mode)
           ) ; defsketch

(defmethod kit.sdl2:mousemotion-event
           (
              (instance xong) timestamp button-mask x y xrel yrel
           )
           (declare (ignorable instance timestamp button-mask xrel yrel))
           (cond
                 (
                    (string= *mode* "playing")
                    (setf *paddle-x* (max 0 (min (- *window-width* *paddle-width*) x)))
                 )
                 (
                    (string= *mode* "level-clear")
                    (setf *hovered-button*
                          (cond
                                (
                                   (point-in-rect-p x y 120 390 160 35) :play
                                )
                                (
                                   (point-in-rect-p x y 120 440 160 35) :quit
                                )
                                (
                                   t nil
                                )
                                ) ; cond
                          ) ; setf
                 )
                 ) ; cond
           ) ; defmethod

(defmethod kit.sdl2:mousebutton-event
           (
              (instance xong) state timestamp button x y
           )
           (
              declare (ignorable instance timestamp)
           )
           (when 
                 (and (string= *mode* "level-clear")
                      (eq state :mousebuttondown)
                      (= button 1)
                      ) ; and
                 (cond
                       (
                          (point-in-rect-p x y 120 390 160 35)
                          (setvar)
                          (setf *hovered-button* nil)
                       )
                       (
                          (point-in-rect-p x y 120 440 160 35)
                          (kit.sdl2:close-window *window*)
                       )
                       ) ; cond
                 ) ; when
           ) ; defun

(defmethod kit.sdl2:keyboard-event
           ( 
             (instance xong) state timestamp repeat-p keysym
           )
           (declare (ignorable instance timestamp repeat-p))
           (let (
                  (held (eq state :keydown))
                  (code (sdl2:scancode-value keysym))
                )
                (cond
                      (
                         (string= *mode* "playing")
                         (cond
                               (
                                  (sdl2:scancode= code :scancode-left)
                                  (setf *key-left-pressed* held)
                               )
                               (
                                  (sdl2:scancode= code :scancode-right)
                                  (setf *key-right-pressed* held)
                               )
                               (
                                  (sdl2:scancode= code :scancode-space)
                                  (setf *key-space-pressed* held
                                        *ball-state* t)
                               )
                               ) ; cond
                      )
                      (
                         (and held (string= *mode* "level-clear"))
                         (cond
                               (
                                  (sdl2:scancode= code :scancode-p)
                                  (setvar)
                                  (setf *hovered-button* nil)
                               )
                               (
                                  (sdl2:scancode= code :scancode-q)
                                  (kit.sdl2:close-window *window*)
                               )
                               ) ; cond
                      )
                      ) ; cond
                ) ; let
           ) ; defmethod
