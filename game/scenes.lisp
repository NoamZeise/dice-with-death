(in-package :game)

;;; Scenes 

(defclass scenes ()
  ((scene-alist :initarg :scenes)))

(defun make-scenes (2d-scenes 3d-scenes)
  (make-instance 'scenes
    :scenes (list (cons :3d 3d-scenes)
		  (cons :2d 2d-scenes))))

(defun get-scene (scenes key)
  (cdr (assoc key (slot-value scenes 'scene-alist))))

(defmacro foreach-scene (scenes (scene) fn)
  (let ((scene-list (gensym)))
    `(loop for (nil . ,scene-list) in (slot-value ,scenes 'scene-alist) do
	   (loop for ,scene in ,scene-list do ,fn))))

(defmethod resize ((scenes scenes) w h)
  (foreach-scene scenes (scene) (resize scene w h)))

(defmethod update ((scenes scenes) dt)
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
	   ;(fw-light (print (gficl:normalise (gficl:-vec light-dir light-pos))))
	   ;(rw-light (print (gficl:normalise (gficl:cross fw-light +world-up+))))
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

;;; 3d scene

(defclass main-scene (camera-scene) ())

(defun make-main-scene ()
  (make-instance
   'main-scene
   :cam-pos (gficl:make-vec '(1.4 3.06 4.5))
   :cam-target (gficl:make-vec '(1.4 2.26 0.3))
   :light-pos (gficl:make-vec '(1.43 4.14 -0.015))
   :light-dir (gficl:make-vec '(1.43 -0.13 -0.015))
   :light-proj (gficl:screen-perspective-matrix +shadow-w+ +shadow-h+ (* pi 0.52) 0.14 20)
   :fov 0.263
   :objects
   (list
    (make-object (get-asset 'plane) (object-matrix '(0 -0.38 0) '(10 1 10))
		 :colour (gficl:make-vec '(0.7 0 0 1)))
    (make-object (get-asset 'table) (object-matrix '(1.5 -0.28 -0.7) '(1 1 1)))
    (make-scales (gficl:make-vec '(0 0 -1))))))

;;; 2d test scene

(defclass rects-scene (scene-2d)
  ())

(defun make-rects-scene ()
  (let ((scene
	  (make-instance
	   'rects-scene
	   :cam-pos (gficl:make-vec '(0 0 0))
	   :objects
	   (list (make-2d-object
		  (make-2d-pos (gficl:make-vec '(10 10)) (gficl:make-vec '(500 500)))
		  (cons :tex (get-asset 'uv)))))))
    
    scene))

(defmethod update-scene ((scene rects-scene) dt)
  (with-slots (cam-pos objects) scene
    (let ((square (car objects)))
      (with-slots ((2d-pos pos)) square
	(with-slots (pos) 2d-pos
	  (gficl:map-keys-down
	   (:left (setf cam-pos (gficl:+vec (gficl:*vec dt (gficl:make-vec '(100 0 0))) cam-pos)))
	   (:right (setf cam-pos (gficl:+vec (gficl:*vec dt (gficl:make-vec '(-100 0 0))) cam-pos)))
	   (:a (setf pos (gficl:+vec (gficl:*vec dt (gficl:make-vec '(-100 0))) pos)))
	   (:d (setf pos (gficl:+vec (gficl:*vec dt (gficl:make-vec '(100 0))) pos)))))
	(update-2d-object-pos square 2d-pos))))
  (call-next-method))
