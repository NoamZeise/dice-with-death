(in-package :game)

;;; Scenes 

(defclass scenes ()
  ((dice-scene :initarg :dice-scene :accessor dice-scene)
   (main-scene :initarg :main-scene :accessor main-scene)
   (scene-alist :initarg :scenes)))

(defun make-scenes ()
  (print :making-scene)
  (let ((dice-scene (make-dice-scene))
	(main-scene (make-main-scene)))
    (resize dice-scene +dice-game-w+ +dice-game-h+)
    (resize main-scene +target-w+ +target-h+)
    (make-instance 'scenes
		   :dice-scene dice-scene
		   :main-scene main-scene
		   :scenes (list (cons :3d (list main-scene))
				 (cons :2d (list dice-scene))))))

(defun get-scene (scenes key)
  (cdr (assoc key (slot-value scenes 'scene-alist))))

(defmacro foreach-scene (scenes (scene) fn)
  (let ((scene-list (gensym)))
    `(loop for (nil . ,scene-list) in (slot-value ,scenes 'scene-alist) do
	   (loop for ,scene in ,scene-list do ,fn))))

(defmethod resize ((scenes scenes) w h)
  (foreach-scene scenes (scene) (resize scene w h)))

(defmethod update ((scenes scenes) dt)
  (set-coins (score-obj (main-scene scenes))
	     (score (dice-scene scenes)))
  (set-coins (anubis-score (main-scene scenes))
	     8)
  (if (dice-finished (dice-scene scenes))
      (if (gficl:key-pressed :enter)
	  (reset-dice (dice-scene scenes))))
  (foreach-scene scenes (scene) (update-scene scene dt)))

;;; 3d test scene

(defclass camera-scene (scene-3d)
  ((rotating :initform nil :type boolean)))

(defmethod update-scene ((obj camera-scene) dt)
  (with-slots (cam-pos cam-target cam-fov rotating light-dir light-pos light-proj) obj
    (let* ((speed (* dt 0.8 (if (gficl:key-down :enter) 4 1)))
	   (move-speed (* 2.5 speed)) (fov-speed (* speed 1.2))
	   (fw (gficl:normalise (gficl:-vec cam-target cam-pos)))
	   (rw  (gficl:normalise (gficl:cross fw +world-up+)))
	   (fw-light  (gficl:normalise (gficl:-vec light-dir light-pos)))
	   (rw-light  (gficl:normalise (gficl:cross fw-light (gficl:make-vec '(1 0 0)))))
	   (target (gficl:-vec cam-pos cam-target))
	   (light-target (gficl:-vec light-pos light-dir)))
      (if (gficl:key-down :left-alt)
	  (progn 
	    ;;(print (list cam-pos cam-target cam-fov))
	    ;;(print (list light-pos light-dir))
	    (gficl:map-keys-down
	     ;; raise/lower camera
	     (:right-alt (setf cam-pos (gficl:+vec cam-pos (gficl:*vec move-speed +world-up+))))
	     (:left-shift (setf cam-pos (gficl:-vec cam-pos (gficl:*vec move-speed +world-up+))))
	     ;; move forward direction
	     (:w (setf target (gficl:rotate-vec target speed rw)))
	     (:a (setf target (gficl:rotate-vec target speed +world-up+)))
	     (:s (setf target (gficl:rotate-vec target (- speed) rw)))
	     (:d (setf target (gficl:rotate-vec target (- speed) +world-up+)))
	     ;;move camera
	     (:up (setf cam-pos (gficl:+vec cam-pos (gficl:*vec move-speed fw))))
	     (:down (setf cam-pos (gficl:-vec cam-pos (gficl:*vec move-speed fw))))
	     (:left (setf cam-pos (gficl:-vec cam-pos (gficl:*vec move-speed rw))))
	     (:right (setf cam-pos (gficl:+vec cam-pos (gficl:*vec move-speed rw))))
	     ;;zoom
	     (:z (setf cam-fov (* cam-fov (- 1 fov-speed)))
		 (resize obj +target-w+ +target-h+))
	     (:x (setf cam-fov (* cam-fov (+ 1 fov-speed)))
		 (resize obj +target-w+ +target-h+))
	     ;; (:right-alt (setf light-pos (gficl:+vec light-pos (gficl:*vec move-speed +world-up+))))
	     ;; (:left-shift (setf light-pos (gficl:-vec light-pos (gficl:*vec move-speed +world-up+))))
	     ;; ;; change light dir
             ;; (:w (setf light-target (gficl:rotate-vec light-target speed rw-light)))
	     ;; (:a (setf light-target (gficl:rotate-vec light-target speed +world-up+)))
	     ;; (:s (setf light-target (gficl:rotate-vec light-target (- speed) rw-light)))
	     ;; (:d (setf light-target (gficl:rotate-vec light-target (- speed) +world-up+)))
	     ;; (:up  (setf light-pos
	     ;; 		 (gficl:+vec light-pos (gficl:*vec speed fw-light))))
	     ;; (:down  (setf light-pos
	     ;; 		   (gficl:-vec light-pos (gficl:*vec speed fw-light))))
	     ;; (:left  (setf light-pos
	     ;; 		   (gficl:+vec light-pos (gficl:*vec speed rw-light))))
	     ;; (:right  (setf light-pos
	     ;; 		    (gficl:-vec light-pos (gficl:*vec speed rw-light))))
	     (:t
	      (setf light-dir
		    (gficl:rotate-vec (light-dir obj) speed
				      (gficl:make-vec '(1 0 0)))))
	     (:y
	      (setf light-dir
		    (gficl:rotate-vec (light-dir obj) speed
				      (gficl:make-vec '(0 1 0))))))))      
      (setf cam-target (gficl:-vec cam-pos target))
      (setf light-dir (gficl:-vec light-pos light-target)))))
