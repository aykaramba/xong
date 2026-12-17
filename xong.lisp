
(defpackage #:xong
            (:use #:cl #:sketch)
            (:export #:xong)
            )

(in-package #:xong)

;; sketch
(defvar *window* nil)
(defvar *game* nil)

;; ball
(defparameter *b-radius* nil)
(defparameter *b-diameter* nil) ; to help us easily test ball position
(defparameter *bvelx* nil)
(defparameter *bvely* nil)
(defparameter *bposx* nil)
(defparameter *bposy* nil)

;; paddle
(defparameter *pposx* nil)
(defparameter *pposy* nil)
(defparameter *pwidth* nil)
(defparameter *pheight* nil)

;; brick
(defparameter *brickposx* nil)
(defparameter *brickposy* nil)
(defparameter *bricksize* nil)
(defparameter *brickalive* nil)

;; game
(defparameter *mode* nil) 
(defparameter *score* nil)
(defparameter *lives* nil)

;; resources
(defparameter *font* (relative-path "fonts/PressStart2P-Regular.ttf" 'xong))

;; helpers
(defun setvar ()
       (setf *b-radius* 10
             *b-diameter* (* *b-radius* 2)
             *bvelx* (nth (random 2) '(-10 10))
             *bvely* -10
             *bposx* (random 400)
             *bposy* (random 800)
                
             )
      
    
       ) ; defun

(setvar)

(defun sdl-thread-alive-p ()
       (and sdl2::*main-thread-channel*
            sdl2::*the-main-thread*
            (bt:thread-alive-p sdl2::*the-main-thread*)
            )) ; defun


(defun window-open-p ()
       (and *window*
            (member *window* (kit.sdl2::all-windows))
            )) ; defun

(defun new ()
  "Return the running game, or start one if no xong window is open."
       (unless (sdl-thread-alive-p)
               (setf sdl2::*main-thread-channel* nil
                     sdl2::*the-main-thread* nil
                     sdl2::*lisp-message-event* nil
                     kit.sdl2::*started* nil)
               (clrhash kit.sdl2::*all-windows*)
               (clrhash kit.sdl2::*idle-render-windows*)
               (sdl2:init :everything)
               ) ; unless
       (if (window-open-p)
           *game*
           (progn (setf *game* (make-instance 'xong)
                        *window* (sketch::sketch-%window *game*)
                        ) ; setf
                  *game*)
           )) ; defun




(defsketch xong
           (
             (title "xong")
             (width 400)
             (height 800)
             (bx (- (/ width 2) 50)) ; iniital value of box, center it
             (left nil)
             (right nil)
             (space nil)
             (ballstate nil) ; state nil -> inside, state t -> out
           )
           ;; background
           (background +white+)
           ;; title
           (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) (text "xong" 200 40))
           ;; info
           ;; title
  (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) (text (princ-to-string bx) 200 70))

  (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) (text (princ-to-string left) 200 100))

  (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) (text (princ-to-string right) 200 130))

  (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) (text (princ-to-string space) 200 160))

  (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) (text (princ-to-string ballstate) 200 190))

  (with-font (make-font :face (load-resource *font*) :color +black+ :size 24 :align :center) (text (princ-to-string *bposy*) 200 220))

    
           ;;            (text bx 200 60))
           ;; bounching ball
           (with-pen (make-pen :fill +gray+)
                     
                     (cond (
                              (eql ballstate nil)
                              (setf *bposx* (+ bx 50 ))
                              (setf *bposy* (- 760 *b-diameter*) )
                           
                           )
                           (
                            (equal ballstate t)
                            (setf *bposx* (+ *bposx* *bvelx*))
                            (setf *bposy* (+ *bposy* *bvely*))

                            ;; nested ball collision tests 
                            (cond (
                                     ;; test x right
                                     (>= (+ *bposx* *b-radius*) width )
                                     (setf *bvelx* (* *bvelx* -1))
                                     (setf *bposx* (- width *b-radius*))
                                  )
                                  (
                                     ;; test x left
                                     (<= (- *bposx* *b-radius*) 0 )
                                     (setf *bvelx* (* *bvelx* -1))
                                     (setf *bposx* (+ 0 *b-radius*))

                                  )
                                  (
                                     ;; text y top
                                     (<= (- *bposy* *b-radius*) 0 )
                                     (setf *bvely* (* *bvely* -1))
                                     (setf *bposy* (+ 0 *b-radius*))

                                                          
                                  )
                                  (
                                     ;; test y bottom
                                   (>= *bposy* (+ height *b-diameter*) )
                                     (setf ballstate nil)
                                     (setvar)
                                                          
                                  )
                          
                                  ) ; cond



                           )
                           
                           
                           
                           
                           )

             (circle *bposx* *bposy*  *b-radius*)
             
                      ) ;; with
  
           ;; line and box
           (with-pen (make-pen :stroke +black+ :fill +black+)
                     (line 0 760 400 760)
                     (cond (
                              ;; increment if left arrow
                              (eq left t)
                              (setf bx (max 0 (- bx 5)))
                                                         
                           )
                           (
                              ;; increment if right arror
                              (eq right t)
                              (setf bx (min (- 399 100) (+ bx 5)))
                                                        
                           )
                           (
                             ;; test right wall
                             (>= bx (- width 100) )
                             (setf bx (- 399 100))
                           )
                           (
                            (<= bx 0)
                            (setf bx 0)
                            
                           )
                           (
                             (and 
                                  (<= bx width)
                                  (>= 0)
                                  (rect bx 750 100 20)
                                  )
                                                        
                            )
                           

                           
                           ) ; cond

                     (rect bx 750 100 20)

             
               ) ; with


  
           ) ; def



(defmethod kit.sdl2:mousemotion-event
           (
              (instance xong) timestamp button-mask x y xrel yrel
           )
           (
              declare (ignorable timestamp button-mask y xrel yrel) ; optional, just silences compiler errors
           )
           (
              with-slots (bx) instance (setf bx x) ; we only set bx, if we needed both it would be (setf bx x by y)
           )
           )

(defmethod kit.sdl2:keyboard-event
           (
             (instance xong) state timestamp repeat-p keysym
           )
           (let (
                  (held (eq state :keydown))
                  (code (sdl2:scancode-value keysym))
                )
                (with-slots (left right space ballstate) instance
                            (cond (
                                    (sdl2:scancode= code :scancode-left)  
                                    (setf left held )
                                  )
                                  (
                                    (sdl2:scancode= code :scancode-right) 
                                    (setf right held)
                                  )
                                  
                                  (
                                   (sdl2:scancode= code :scancode-space) 
                                   (setf space held)
                                   (setf ballstate t)
                                   )
                                  )))) ; def


;; (make-instance 'xong)
