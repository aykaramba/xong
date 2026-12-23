(asdf:defsystem #:xong
  :description "A Breakout-style arcade game built in Common Lisp with Sketch and SDL2."
  :author "rtaylor"
  :license "GPL-3.0-or-later"
  :version "0.1.0"
  :depends-on (#:sketch
               #:sdl2
               #:sdl2kit
               #:bordeaux-threads)
  :serial t
  :components ((:file "xong")))
