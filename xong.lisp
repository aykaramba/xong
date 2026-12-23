(defpackage #:xong
  (:use #:cl #:sketch)
  (:export #:start #:xong))

(in-package #:xong)

;;; Game window helpers

(defun sdl-thread-alive-p ()
  "Return T if SDL2's background rendering thread and message channel are still running."
  (and sdl2::*main-thread-channel*
       sdl2::*the-main-thread*
       (bt:thread-alive-p sdl2::*the-main-thread*)))

(defun window-open-p ()
  "Return T if *WINDOW* exists and is still registered as an open SDL2 window."
  (and *window*
       (member *window* (kit.sdl2::all-windows))))

(defun start ()
  "Return the running game, or start one if no xong window is open."
  ;; Set vars before we do anything.
  (setvar)
  ;; If the SDL2 thread died after a crash or close, clear stale globals and re-init SDL2.
  (unless (sdl-thread-alive-p)
    (setf sdl2::*main-thread-channel* nil
          sdl2::*the-main-thread* nil
          sdl2::*lisp-message-event* nil
          kit.sdl2::*started* nil)
    (clrhash kit.sdl2::*all-windows*)
    (clrhash kit.sdl2::*idle-render-windows*)
    (sdl2:init :everything))
  ;; Reuse the active window if open; otherwise create a new sketch instance and store its window.
  (if (window-open-p)
      *game*
      (progn
        (setf *game* (make-instance 'xong)
              *window* (sketch::sketch-%window *game*))
        *game*)))

;;; Data structures

(defstruct paddle
  (x *paddle-position-x*)
  (y *paddle-position-y*)
  (w *paddle-width*)
  (h *paddle-height*))

(defstruct brick
  (x *brick-position-x*)
  (y *brick-position-y*)
  (w *brick-width*)
  (h *brick-height*)
  (alive *brick-alive*))

;;; Variables

;; Sketch
(defvar *window* nil)
(defvar *game* nil)

;; Window properties
(defvar *window-width* 400)
(defvar *window-height* 800)

;; Input
(defvar *key-left-pressed* nil)
(defvar *key-right-pressed* nil)
(defvar *key-space-pressed* nil)

;; Ball
(defvar *ball-radius* nil)
(defvar *ball-diameter* nil) ; to help us easily test ball position
(defvar *ball-velocity-x* nil)
(defvar *ball-velocity-y* nil)
(defvar *ball-position-x* nil)
(defvar *ball-position-y* nil)
(defvar *ball-state* nil) ; nil == waiting, t => in play

;; Paddle
(defvar *paddle* nil)
(defvar *paddle-x* nil)
(defvar *paddle-position-x* nil)
(defvar *paddle-position-y* nil)
(defvar *paddle-width* nil)
(defvar *paddle-height* nil)

;; Bricks
(defvar *bricks* nil)
(defvar *brick-position-x* nil)
(defvar *brick-position-y* nil)
(defvar *brick-width* nil)
(defvar *brick-height* nil)
(defvar *brick-alive* nil)
(defvar *hovered-button* nil) ; :play, :quit, or nil

;; Dynamic data
(defvar *mode* nil) ; keywords: cutscene, title, level-clear, playing
(defvar *score* nil)
(defvar *lives* nil)
(defvar *number-of-bricks* nil)

;; Resources
(defvar *font* (relative-path "fonts/PressStart2P-Regular.ttf" 'xong))

;;; Helpers

(defun create-bricks-01 ()
  (loop for row from 0 below 3
        append (loop for col from 0 below 5
                     do (incf *number-of-bricks*)
                     collect (make-brick :x (+ 25 (* col 70))
                                         :y (+ 80 (* row 30))
                                         :w 60
                                         :h 20
                                         :alive t))))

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
        *bricks* (create-bricks-01)))

(defun check-box-collision (target)
  (let* (;; Box variables
         (box-left (etypecase target
                     (paddle (paddle-x target))
                     (brick (brick-x target))))
         (box-right (+ box-left (etypecase target
                                  (paddle (paddle-w target))
                                  (brick (brick-w target)))))
         (box-top (etypecase target
                    (paddle (paddle-y target))
                    (brick (brick-y target))))
         (box-bottom (+ box-top (etypecase target
                                  (paddle (paddle-h target))
                                  (brick (brick-h target)))))
         ;; Ball variables
         (ball-left (- *ball-position-x* *ball-radius*))
         (ball-right (+ *ball-position-x* *ball-radius*))
         (ball-top (- *ball-position-y* *ball-radius*))
         (ball-bottom (+ *ball-position-y* *ball-radius*)))
    ;; Ball testing - if all of these tests are true
    (when (and (>= ball-right box-left)
               (<= ball-left box-right)
               (>= ball-bottom box-top)
               (<= ball-top box-bottom))
      ;; Then test for pixel overlap
      (let* ((overlap-top (- ball-bottom box-top))
             (overlap-bottom (- box-bottom ball-top))
             (overlap-left (- ball-right box-left))
             (overlap-right (- box-right ball-left))
             (smallest (min overlap-top overlap-bottom overlap-left overlap-right)))
        (cond
          ((= smallest overlap-top)
           (setf *ball-velocity-y* (- (abs *ball-velocity-y*))
                 *ball-position-y* (- box-top *ball-radius*)))
          ((= smallest overlap-bottom)
           (setf *ball-velocity-y* (abs *ball-velocity-y*)
                 *ball-position-y* (+ box-bottom *ball-radius*)))
          ((= smallest overlap-left)
           (setf *ball-velocity-x* (- (abs *ball-velocity-x*))
                 *ball-position-x* (- box-left *ball-radius*)))
          ((= smallest overlap-right)
           (setf *ball-velocity-x* (abs *ball-velocity-x*)
                 *ball-position-x* (+ box-right *ball-radius*)))))
      t)))

(defun debug-info ()
  (with-font (make-font :face (load-resource *font*) :color +red+ :size 24 :align :center)
    ;; (text (princ-to-string *paddle-x*) 200 70)
    ;; (text (princ-to-string *key-left-pressed*) 200 100)
    ;; (text (princ-to-string *key-right-pressed*) 200 130)
    ;; (text (princ-to-string space) 200 160)
    ;; (text (princ-to-string *ball-state*) 200 190)
    ;; (text (princ-to-string *ball-position-y*) 200 220)
    ;; (text (princ-to-string *number-of-bricks*) 200 250)
    (text (princ-to-string *mode*) 200 280)))

(defun point-in-rect-p (px py rx ry rw rh)
  (and (>= px rx)
       (<= px (+ rx rw))
       (>= py ry)
       (<= py (+ ry rh))))

(defun cutscene-1 ()
  ;; Centered 300x200 semi-transparent overlay box on your 400x800 window
  (with-pen (make-pen :stroke +white+ :fill (rgb 0.0 0.0 0.0 0.75))
    (rect 50 300 300 200))
  (with-font (make-font :face (load-resource *font*) :color +white+ :size 20 :align :center)
    (text "LEVEL CLEAR!" 200 340))
  ;; Change text color dynamically when hovered
  (with-font (make-font :face (load-resource *font*)
                        :color (if (eq *hovered-button* :play) +yellow+ +white+)
                        :size 20 :align :center)
    (text "PLAY" 200 400))
  (with-font (make-font :face (load-resource *font*)
                        :color (if (eq *hovered-button* :quit) +yellow+ +white+)
                        :size 20 :align :center)
    (text "QUIT" 200 450)))

(defun game-mode ()
  (cond
    ((string= *mode* "level-clear")
     (cutscene-1))
    ((string= *mode* "playing")
     (update-and-draw-game))))

(defun update-and-draw-game ()
  ;; Background
  (background +white+)
  ;; Title
  (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center)
    (text "XONG" 200 30))

  ;; 1. Paddle movement runs every frame unconditionally
  (cond
    ((eql *key-left-pressed* t)
     (setf *paddle-x* (max 0 (- *paddle-x* 5))))
    ((eql *key-right-pressed* t)
     (setf *paddle-x* (min (- *window-width* *paddle-width*) (+ *paddle-x* 5)))))

  ;; 2. Ball state & wall collisions
  (cond
    ;; Ball waiting on paddle
    ((eql *ball-state* nil)
     (setf *ball-position-x* (+ *paddle-x* (/ *paddle-width* 2))
           *ball-position-y* (- 760 *ball-diameter*)))

    ;; Ball in play
    ((eql *ball-state* t)
     (setf *ball-position-x* (+ *ball-position-x* *ball-velocity-x*)
           *ball-position-y* (+ *ball-position-y* *ball-velocity-y*))

     ;; Horizontal wall collisions
     (cond
       ((>= (+ *ball-position-x* *ball-radius*) *window-width*)
        (setf *ball-velocity-x* (* *ball-velocity-x* -1)
              *ball-position-x* (- *window-width* *ball-radius*)))
       ((<= (- *ball-position-x* *ball-radius*) 0)
        (setf *ball-velocity-x* (* *ball-velocity-x* -1)
              *ball-position-x* *ball-radius*)))

     ;; Vertical wall collisions
     (cond
       ((<= (- *ball-position-y* *ball-radius*) 0)
        (setf *ball-velocity-y* (* *ball-velocity-y* -1)
              *ball-position-y* *ball-radius*))
       ;; If the ball is below bottom window border
       ((>= *ball-position-y* (+ *window-height* *ball-radius*))
        (setf *ball-state* nil)
        (setvar)
        (setf *mode* "playing")))))

  ;; Draw bricks
  (dolist (n *bricks*)
    (with-pen (make-pen :stroke +black+ :fill +black+)
      ;; Draw only live bricks
      (when (eql t (brick-alive n))
        (rect (brick-x n) (brick-y n) (brick-w n) (brick-h n))
        (when (check-box-collision n)
          (setf (brick-alive n) nil)
          (decf *number-of-bricks*)
          ;; ---> number of bricks code here
          (when (zerop *number-of-bricks*)
            (setf *mode* "level-clear"
                  *ball-state* nil))))))

  ;; Line
  (with-pen (make-pen :stroke +black+ :fill +black+)
    (line 0 760 400 760))

  ;; Paddle
  (with-pen (make-pen :stroke +black+ :fill +black+)
    (rect *paddle-x* *paddle-position-y* *paddle-width* *paddle-height*))
  (setf (paddle-x *paddle*) *paddle-x*)
  (check-box-collision *paddle*)

  ;; Ball
  (with-pen (make-pen :fill +gray+)
    (circle *ball-position-x* *ball-position-y* *ball-radius*))

  ;; Debug info
  ;; (debug-info)
  )

(defsketch xong
  ((title "XONG")
   (width *window-width*)
   (height *window-height*))
  (game-mode))

;;; Input

(defmethod kit.sdl2:mousemotion-event
    ((instance xong) timestamp button-mask x y xrel yrel)
  (declare (ignorable instance timestamp button-mask xrel yrel))
  (cond
    ((string= *mode* "playing")
     (setf *paddle-x* (max 0 (min (- *window-width* *paddle-width*) x))))
    ((string= *mode* "level-clear")
     (setf *hovered-button*
           (cond
             ((point-in-rect-p x y 120 390 160 35) :play)
             ((point-in-rect-p x y 120 440 160 35) :quit)
             (t nil))))))

(defmethod kit.sdl2:mousebutton-event
    ((instance xong) state timestamp button x y)
  (declare (ignorable instance timestamp))
  (when (and (string= *mode* "level-clear")
             (eq state :mousebuttondown)
             (= button 1))
    (cond
      ((point-in-rect-p x y 120 390 160 35)
       (setvar)
       (setf *hovered-button* nil))
      ((point-in-rect-p x y 120 440 160 35)
       (kit.sdl2:close-window *window*)))))

(defmethod kit.sdl2:keyboard-event
    ((instance xong) state timestamp repeat-p keysym)
  (declare (ignorable instance timestamp repeat-p))
  (let ((held (eq state :keydown))
        (code (sdl2:scancode-value keysym)))
    (cond
      ((string= *mode* "playing")
       (cond
         ((sdl2:scancode= code :scancode-left)
          (setf *key-left-pressed* held))
         ((sdl2:scancode= code :scancode-right)
          (setf *key-right-pressed* held))
         ((sdl2:scancode= code :scancode-space)
          (setf *key-space-pressed* held
                *ball-state* t))))
      ((and held (string= *mode* "level-clear"))
       (cond
         ((sdl2:scancode= code :scancode-p)
          (setvar)
          (setf *hovered-button* nil))
         ((sdl2:scancode= code :scancode-q)
          (kit.sdl2:close-window *window*)))))))
