
;; deepseek common lisp

(ql:quickload '(:sdl2 :sdl2-image :sdl2-ttf))

(defpackage :pong
  (:use :cl)
  (:export :run-pong))

(in-package :pong)

;; Game Constants
(defconstant +screen-width+ 800)
(defconstant +screen-height+ 600)
(defconstant +paddle-width+ 20)
(defconstant +paddle-height+ 100)
(defconstant +ball-size+ 20)
(defconstant +initial-ball-speed+ 5)
(defconstant +paddle-speed+ 8)
(defconstant +speed-increase-factor+ 1.02)

;; Game State
(defvar *player-y* (/ (- +screen-height+ +paddle-height+) 2))
(defvar *computer-y* (/ (- +screen-height+ +paddle-height+) 2))
(defvar *ball-x* (/ +screen-width+ 2))
(defvar *ball-y* (/ +screen-height+ 2))
(defvar *ball-dx* +initial-ball-speed+)
(defvar *ball-dy* +initial-ball-speed+)
(defvar *score* 0)
(defvar *high-score* 0)
(defvar *ball-speed* +initial-ball-speed+)

;; Initialize SDL2
(defun initialize-sdl ()
  (sdl2:init :video)
  (sdl2-ttf:init)
  (sdl2:create-window :title "Pong" :w +screen-width+ :h +screen-height+)
  (sdl2:create-renderer -1 :accelerated))

;; Load a font
(defun load-font ()
  ;;(sdl2-ttf:open-font "path/to/font.ttf" 32)
  (sdl2-ttf:open-font "/usr/share/fonts/liberation/LiberationSans-Regular.ttf" 32)
   )  ; Replace with a valid font path

;; Draw text on the screen
(defun draw-text (renderer font text x y r g b a)
  (let* ((surface (sdl2-ttf:render-text-solid font text r g b a))
         (texture (sdl2:create-texture-from-surface renderer surface)))
    (sdl2:render-copy renderer texture :dest-rect (sdl2:make-rect x y (sdl2:surface-width surface) (sdl2:surface-height surface)))
    (sdl2:free-surface surface)
    (sdl2:destroy-texture texture)))

;; Draw a rectangle
(defun draw-rect (renderer x y width height r g b a)
  (sdl2:set-render-draw-color renderer r g b a)
  (sdl2:render-fill-rect renderer (sdl2:make-rect x y width height)))

;; Clear the screen
(defun clear-screen (renderer)
  (sdl2:set-render-draw-color renderer 0 0 0 255)
  (sdl2:render-clear renderer))

;; Update player paddle position
(defun update-player (direction)
  (setf *player-y* (max 0 (min (- +screen-height+ +paddle-height+)
                              (+ *player-y* (* direction +paddle-speed+))))))

;; Simple AI for computer paddle
(defun update-computer ()
  (let ((target-y (- *ball-y* (/ +paddle-height+ 2))))
    (setf *computer-y* (max 0 (min (- +screen-height+ +paddle-height+)
                                   (+ *computer-y* (if (< *computer-y* target-y) +paddle-speed+ (- +paddle-speed+))))))))

;; Update ball position
(defun update-ball ()
  (incf *ball-x* *ball-dx*)
  (incf *ball-y* *ball-dy*)
  ;; Collision with paddles
  (when (or (and (<= *ball-x* +paddle-width+)
                 (>= *ball-y* *player-y*)
                 (<= *ball-y* (+ *player-y* +paddle-height+)))
            (and (>= *ball-x* (- +screen-width+ +paddle-width+ +ball-size+))
                 (>= *ball-y* *computer-y*)
                 (<= *ball-y* (+ *computer-y* +paddle-height+))))
    (setf *ball-dx* (- *ball-dx*))
    (incf *score*)
    (setf *ball-speed* (* *ball-speed* +speed-increase-factor+)))
  ;; Collision with top and bottom walls
  (when (or (<= *ball-y* 0) (>= *ball-y* (- +screen-height+ +ball-size+)))
    (setf *ball-dy* (- *ball-dy*)))
  ;; Reset ball if it goes out of bounds
  (when (or (<= *ball-x* 0) (>= *ball-x* +screen-width+))
    (setf *ball-x* (/ +screen-width+ 2))
    (setf *ball-y* (/ +screen-height+ 2))
    (setf *high-score* (max *high-score* *score*))
    (setf *score* 0)
    (setf *ball-speed* +initial-ball-speed+)))

;; Main game loop
(defun game-loop (renderer font)
  (sdl2:with-event-loop (:method :poll)
    (:idle ()
      (clear-screen renderer)
      ;; Draw paddles and ball
      (draw-rect renderer 0 *player-y* +paddle-width+ +paddle-height+ 255 255 0 255)   ; Yellow
      (draw-rect renderer (- +screen-width+ +paddle-width+) *computer-y* +paddle-width+ +paddle-height+ 0 0 255 255)   ; Blue
      (draw-rect renderer *ball-x* *ball-y* +ball-size+ +ball-size+ 255 0 0 255)       ; Red
      ;; Draw high score and current score
      (draw-text renderer font (format nil "High Score: ~a" *high-score*) (- (/ +screen-width+ 2) 100) 10 255 255 255 255)
      (draw-text renderer font (format nil "Score: ~a" *score*) (- (/ +screen-width+ 2) 50) 50 255 255 255 255)
      ;; Update game state
      (update-computer)
      (update-ball)
      (sdl2:render-present renderer)
      (sdl2:delay 16)) ; ~60 FPS
    (:keydown (:keysym keysym)
      (case (sdl2:scancode keysym)
        (:scancode-w (update-player -1))
        (:scancode-s (update-player 1))
        (:scancode-q (sdl2:push-quit-event))))
    (:quit () t)))

;; Welcome screen
(defun welcome-screen (renderer font)
  (sdl2:with-event-loop (:method :poll)
    (:idle ()
      (clear-screen renderer)
      (draw-text renderer font "Welcome to Pong!" 250 250 255 255 255 255)
      (draw-text renderer font "Press SPACE to Start" 230 300 255 255 255 255)
      (sdl2:render-present renderer)
      (sdl2:delay 16))
    (:keydown (:keysym keysym)
      (when (eq (sdl2:scancode keysym) :scancode-space)
        (return-from welcome-screen)))
    (:quit () t)))

;; Run the game
(defun run-pong ()
  (sdl2:with-init (:video)
    (sdl2-ttf:init)
    (sdl2:with-window (window :title "Pong" :w +screen-width+ :h +screen-height+)
      (sdl2:with-renderer (renderer window :flags '(:accelerated))
        (let ((font (load-font)))
          (welcome-screen renderer font)
          (game-loop renderer font))))))

;; Start the game
(run-pong)

