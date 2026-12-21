(defpackage #:xong
  (:use #:cl #:sketch)
  (:export #:xong))

(in-package #:xong)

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
(defparameter *ball-state*      nil) ; nil == waiting, t => in play

;; paddle
(defparameter *paddle-position-x* nil)
(defparameter *paddle-position-y* nil)
(defparameter *paddle-width*      nil)
(defparameter *paddle-height*     nil)

;; bricks
(defparameter *brick-position-x* nil)
(defparameter *brick-position-y* nil)
(defparameter *brick-size*       nil)
(defparameter *brick-alive*      nil)
(defparameter *bricks*           nil)

;; game
(defparameter *mode*  nil)
(defparameter *score* nil)
(defparameter *lives* nil)

;; resources
(defparameter *font* (relative-path "fonts/PressStart2P-Regular.ttf" 'xong))

;; structs
(defstruct box
  x
  y
  width
  height
  (alive t))

;; helpers
(defun make-bricks ()
  (setf *brick-size* 40
        *bricks* nil)
  (dotimes (row 4)
    (dotimes (col 8)
      (setf *brick-position-x* (+ 20 (* col (+ *brick-size* 5)))
            *brick-position-y* (+ 260 (* row (+ (/ *brick-size* 2) 5)))
            *brick-alive*      t)
      (push (make-box :x *brick-position-x*
                      :y *brick-position-y*
                      :width *brick-size*
                      :height (/ *brick-size* 2)
                      :alive *brick-alive*)
            *bricks*))))

(defun setvar ()
  (setf *ball-radius*       10
        *ball-diameter*     (* *ball-radius* 2)
        *ball-velocity-x*   (nth (random 2) '(-10 10))
        *ball-velocity-y*   -10
        *ball-position-x*   (random 400)
        *ball-position-y*   (random 800)
        *paddle-width*      100
        *paddle-height*     20
        *paddle-position-x* (- (/ 400 2) (/ *paddle-width* 2))
        *paddle-position-y* 750)
  (make-bricks))

(setvar)

(defun check-box-collision (target)
  (let* ((box-left    (box-x target))
         (box-right   (+ (box-x target) (box-width target)))
         (box-top     (box-y target))
         (box-bottom  (+ (box-y target) (box-height target)))
         (ball-left   (- *ball-position-x* *ball-radius*))
         (ball-right  (+ *ball-position-x* *ball-radius*))
         (ball-top    (- *ball-position-y* *ball-radius*))
         (ball-bottom (+ *ball-position-y* *ball-radius*)))

    ;; Only proceed if target is alive and all 4 edges overlap
    (when (and (eql (box-alive target) t)
               (>= ball-right box-left)
               (<= ball-left box-right)
               (>= ball-bottom box-top)
               (<= ball-top box-bottom))

      ;; Measure penetration depth on each edge
      (let* ((overlap-top    (- ball-bottom box-top))
             (overlap-bottom (- box-bottom ball-top))
             (overlap-left   (- ball-right box-left))
             (overlap-right  (- box-right ball-left))
             (min-overlap    (min overlap-top overlap-bottom overlap-left overlap-right)))

        (cond
          ;; Hit top edge
          ((= min-overlap overlap-top)
           (setf *ball-velocity-y* (* *ball-velocity-y* -1))
           (setf *ball-position-y* (- box-top *ball-radius*)))

          ;; Hit bottom edge
          ((= min-overlap overlap-bottom)
           (setf *ball-velocity-y* (* *ball-velocity-y* -1))
           (setf *ball-position-y* (+ box-bottom *ball-radius*)))

          ;; Hit left edge
          ((= min-overlap overlap-left)
           (setf *ball-velocity-x* (* *ball-velocity-x* -1))
           (setf *ball-position-x* (- box-left *ball-radius*)))

          ;; Hit right edge
          ((= min-overlap overlap-right)
           (setf *ball-velocity-x* (* *ball-velocity-x* -1))
           (setf *ball-position-x* (+ box-right *ball-radius*))))

        ;; Return t so the caller knows a hit occurred
        t))))

(defun sdl-thread-alive-p ()
  (and sdl2::*main-thread-channel*
       sdl2::*the-main-thread*
       (bt:thread-alive-p sdl2::*the-main-thread*)))

(defun window-open-p ()
  (and *window*
       (member *window* (kit.sdl2::all-windows))))

(defun new ()
  "Return the running game, or start one if no xong window is open."
  (unless (sdl-thread-alive-p)
    (setf sdl2::*main-thread-channel* nil
          sdl2::*the-main-thread* nil
          sdl2::*lisp-message-event* nil
          kit.sdl2::*started* nil)
    (clrhash kit.sdl2::*all-windows*)
    (clrhash kit.sdl2::*idle-render-windows*)
    (sdl2:init :everything))
  (if (window-open-p)
      *game*
      (progn (setf *game* (make-instance 'xong)
                   *window* (sketch::sketch-%window *game*))
             *game*)))

(defsketch xong
    ((title "xong")
     (width 400)
     (height 800)
     (left nil)
     (right nil)
     (space nil))

  ;; background
  (background +white+)

  ;; title & info
  (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center)
    (text "xong" 200 40)
    (text (princ-to-string *paddle-position-x*) 200 70)
    (text (princ-to-string left) 200 100)
    (text (princ-to-string right) 200 130)
    (text (princ-to-string space) 200 160)
    (text (princ-to-string *ball-state*) 200 190)
    (text (princ-to-string *ball-position-y*) 200 220))

  ;; 1. Paddle movement runs every frame unconditionally
  (cond
    ((eql left t)
     (setf *paddle-position-x* (max 0 (- *paddle-position-x* 5))))
    ((eql right t)
     (setf *paddle-position-x* (min (- width *paddle-width*) (+ *paddle-position-x* 5)))))

  ;; 2. Ball state & collisions
  (cond
    ;; ball waiting on paddle
    ((eql *ball-state* nil)
     (setf *ball-position-x* (+ *paddle-position-x* (/ *paddle-width* 2)))
     (setf *ball-position-y* (- *paddle-position-y* *ball-radius*)))

    ;; ball in play
    ((eql *ball-state* t)
     (setf *ball-position-x* (+ *ball-position-x* *ball-velocity-x*))
     (setf *ball-position-y* (+ *ball-position-y* *ball-velocity-y*))

     ;; horizontal wall collisions
     (cond
       ((>= (+ *ball-position-x* *ball-radius*) width)
        (setf *ball-velocity-x* (* *ball-velocity-x* -1))
        (setf *ball-position-x* (- width *ball-radius*)))
       ((<= (- *ball-position-x* *ball-radius*) 0)
        (setf *ball-velocity-x* (* *ball-velocity-x* -1))
        (setf *ball-position-x* (+ 0 *ball-radius*))))

     ;; vertical wall collisions
     (cond
       ((<= (- *ball-position-y* *ball-radius*) 0)
        (setf *ball-velocity-y* (* *ball-velocity-y* -1))
        (setf *ball-position-y* (+ 0 *ball-radius*)))
       ((>= *ball-position-y* (+ height *ball-radius*))
        (setf *ball-state* nil)
        (setvar)))

     ;; paddle collision
     (check-box-collision (make-box :x *paddle-position-x*
                                    :y *paddle-position-y*
                                    :width *paddle-width*
                                    :height *paddle-height*
                                    :alive t))

     ;; brick collisions
     (dolist (brick *bricks*)
       (when (eql (check-box-collision brick) t)
         (setf (box-alive brick) nil)))))

  ;; line
  (with-pen (make-pen :stroke +black+ :fill +black+)
    (line 0 760 400 760))

  ;; paddle
  (with-pen (make-pen :stroke +black+ :fill +black+)
    (rect *paddle-position-x* *paddle-position-y* *paddle-width* *paddle-height*))

  ;; bricks
  (dolist (brick *bricks*)
    (when (eql (box-alive brick) t)
      (with-pen (make-pen :stroke +black+ :fill +gray+)
        (rect (box-x brick) (box-y brick) (box-width brick) (box-height brick)))))

  ;; ball
  (with-pen (make-pen :fill +gray+)
    (circle *ball-position-x* *ball-position-y* *ball-radius*)))

(defmethod kit.sdl2:mousemotion-event ((instance xong) timestamp button-mask x y xrel yrel)
  (declare (ignorable timestamp button-mask y xrel yrel))
  (with-slots (width) instance
    (setf *paddle-position-x* (max 0 (min (- width *paddle-width*) x)))))

(defmethod kit.sdl2:keyboard-event ((instance xong) state timestamp repeat-p keysym)
  (let ((held (eq state :keydown))
        (code (sdl2:scancode-value keysym)))
    (with-slots (left right space) instance
      (cond
        ((sdl2:scancode= code :scancode-left)
         (setf left held))
        ((sdl2:scancode= code :scancode-right)
         (setf right held))
        ((sdl2:scancode= code :scancode-space)
         (setf space held)
         (setf *ball-state* t))))))



