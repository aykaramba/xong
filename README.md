# XONG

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

<p align="center">
<img width="400" height="800" alt="test" src="https://github.com/user-attachments/assets/bd678a85-fd10-4d03-b899-50c760b77928" />
</p>

## Quickstart

1. Ensure you have a Common Lisp implementation (such as SBCL) with Quicklisp and SDL2 development libraries installed on your system.
2. Git clone this repo to your ~/common-lisp or ~/quicklisp/local-projects folder.
3. Load and launch the game from your REPL:

## LISP
```
(ql:quickload :xong)
(xong:start)
```

## Controls

### Gameplay
• Left / Right Arrow Keys or Mouse Move: Move the paddle horizontally
• Spacebar: Launch the ball from the paddle

### Level Clear Menu
• P or Left-Click PLAY: Start a new round
• Q or Left-Click QUIT: Close the game window

## License
GNU General Public License v3.0 (GPL-3.0-or-later).
