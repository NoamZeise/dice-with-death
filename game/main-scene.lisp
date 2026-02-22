(in-package :game)

(defclass cam-state ()
  ((pos :initarg :pos)
   (target :initarg :target)
   (fov :initarg :fov)))

(defun make-cam-state (pos target &optional (fov 0.263))
  (make-instance
   'cam-state
   :pos pos
   :target target
   :fov fov))

(defclass main-scene (camera-scene)
  ((overview-pos
     :initform
     (make-cam-state (gficl:make-vec '(1.4 3.06 4.5))
		     (gficl:make-vec '(1.4 2.26 0.3))))
   (table-pos
    :initform
    (make-cam-state (gficl:make-vec '(1.39 3.73 2.04))
		    (gficl:make-vec '(1.34 0.44 -0.72))))
   (score-obj :initarg :score-obj :accessor score-obj)
   (anubis-score :initarg :anubis-score :accessor anubis-score)))

(defun make-main-scene ()
  (let* ((score-obj
	  (make-score
	   (object-matrix
	    '(0.4 1.55 0.2)
	    '(0.06 0.06 0.06))))
	 (anubis-score
	  (make-score
	   (object-matrix
	    '(2.3 1.55 0.2)
	    '(0.06 0.06 0.06))))
	 (main
	  (make-instance
	   'main-scene
	   :cam-pos (gficl:make-vec '(1.4 3.06 4.5))
	   :cam-target (gficl:make-vec '(1.4 2.26 0.3))
	   :light-pos (gficl:make-vec '(1.43 4.03 -0.015))
	   :light-dir (gficl:make-vec '(1.43 -0.23 -0.015))
	   :light-proj (gficl:screen-perspective-matrix +shadow-w+ +shadow-h+ (* pi 0.52) 0.14 20)
	   :fov 0.263
	   :score-obj score-obj
	   :anubis-score anubis-score
	   :objects
	   (list
	    (make-object (get-asset 'plane)
			 (object-matrix '(0 -0.38 0) '(10 1 10))
			 :colour (gficl:make-vec '(0.01 0.02 0.05 1)))
	    (make-object (get-asset 'anubis)
			 (gficl:*mat
			  (object-matrix '(1.5 2.5 -2) '(1 1 1))
			  (gficl:make-matrix-from-data
			   '((0 0 -1 0)
			     (0 1 0 0)
			     (1 0 0 0)
			     (0 0 0 1))))
			 :colour (gficl:make-vec '(0 0 0 1)))
	    (make-object
	     (get-asset 'table)
	     (object-matrix '(1.5 -0.28 -0.7) '(1 1 1))
	     :colour (gficl:make-vec '(0.4 0.3 0.2 1)))
	    (make-object
	     (get-asset 'lamp)
	     (object-matrix '(1.4 5.8 0) '(1 1 1))
	     :colour (gficl:make-vec '(0.4 0.3 0.2 1)))
	    (make-scales
	     (gficl:make-vec '(0 0 -1))
	     (gficl:make-vec '(0.8 0.8 0.1 1.0)))
	    (make-play-mat
	     (gficl:*mat
	      (object-matrix '(1.4 1.55 0.5) '(0.8 1 0.4))
	      (gficl:make-matrix-from-data
	       '((-1 0 0 0)
		 (0 1 0 0)
		 (0 0 -1 0)
		 (0 0 0 1)))))
	    score-obj anubis-score))))
    (set-cam main (slot-value main 'overview-pos))
    main))

(defun set-cam (scene cam-data)
  (with-slots (pos target fov) cam-data
    (setf (slot-value scene 'cam-pos) pos)
    (setf (slot-value scene 'cam-target) target)
    (setf (slot-value scene 'cam-fov) fov)))

(defmethod update-scene ((scene main-scene) dt)
 (gficl:map-keys-pressed
  (:up (set-cam scene (slot-value scene 'table-pos)))
  (:down (set-cam scene (slot-value scene 'overview-pos))))
 (loop for o in (slot-value scene 'objects) do (update o dt))
 (call-next-method))

(defmethod update ((s object) dt)
  ())
