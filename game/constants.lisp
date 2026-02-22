(in-package :game)

(defconstant +msaa-samples+ 8)

(defconstant +target-w+ 576)
(defconstant +target-h+ 440)

(defconstant +shadow-w+ 1024)
(defconstant +shadow-h+ 1024)

(defconstant +dice-game-w+ 400)
(defconstant +dice-game-h+ 200)

;; dice scoring

(defparameter *full-house* 30)
(defparameter *4-kind* 30)
(defparameter *5-kind* 100)
(defparameter *small-straight* 30)
(defparameter *large-straight* 50)
