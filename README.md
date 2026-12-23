#XONG

```
;;
;;  __  _____  _   _  ____ 
;;  \ \/ / _ \| \ | |/ ___|
;;   \  / | | |  \| | |  _ 
;;   /  \ |_| | |\  | |_| |
;;  /_/\_\___/|_| \_|\____|
;;
```

XONG is a minimalist Breakout-style arcade game written in Common Lisp using the Sketch graphics framework and SDL2. Bounce the ball off your paddle to break every brick on the board, then replay or quit from the level-clear menu.

Quickstart

1. Ensure you have a Common Lisp implementation (such as SBCL) with Quicklisp and SDL2 development libraries installed on your system.
2. Clone or symlink this repository into your Quicklisp local-projects/ directory (or add the folder to your ASDF central registry).
3. Load and launch the game from your REPL:

lisp
(ql:quickload :xong)
(xong:start)

Controls


Gameplay

• Left / Right Arrow Keys or Mouse Move: Move the paddle horizontally
• Spacebar: Launch the ball from the paddle

Level Clear Menu

• P or Left-Click PLAY: Start a new round
• Q or Left-Click QUIT: Close the game window

License

Licensed under the GNU General Public License v3.0 (GPL-3.0-or-later).
