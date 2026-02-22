(in-package :game)

;;; 2d objects

(defclass 2d-pos ()
  ((pos :initarg :pos :type gficl:vec)
   (size :initarg :size :type gficl:vec)
   (depth :initarg :depth :type float)
   (rotate :initarg :rotate :type float)))

(defun make-2d-pos (pos size &key (depth 0) (rotate 0))
  (make-instance
   '2d-pos
   :pos pos
   :size size
   :depth depth
   :rotate rotate))

(defun get-2d-pos-matrix (2d-pos)
  (with-slots (pos size depth rotate) 2d-pos
    (let ((x (gficl:vec-ref pos 0))
	  (y (gficl:vec-ref pos 1))
	  (w (gficl:vec-ref size 0))
	  (h (gficl:vec-ref size 1)))
      (gficl:2d-rect-matrix (gficl:make-vec (list x y w h))
			    :rotation rotate
			    :pivot (gficl:make-vec (list (/ w 2) (/ h 2)))))))

(defun interp-pos (interp p1 p2)
  (gficl:+vec p1 (gficl:*vec interp (gficl:-vec p2 p1))))

(defun interp-diff (speed p1 p2 rotate?)
  (let ((p1-pos (slot-value p1 'pos))
	(p2-pos (slot-value p2 'pos))
	(p1-rot (slot-value p1 'rotate))
	(p2-rot (slot-value p2 'rotate)))
    (list
     (make-2d-pos 
      (gficl:+vec
       p1-pos (gficl:*vec speed (gficl:-vec p2-pos p1-pos)))
      (slot-value p1 'size)
      :rotate
      (if rotate?
	  (+ p1-rot (* speed (- p2-rot p1-rot)))
	p1-rot))
     (and (> 5 (gficl:magnitude (gficl:-vec p2-pos p1-pos)))))))

;; 2d object

(defclass 2d-object (object)
  ((pos :initarg :pos :type 2d-pos)))

(defun make-2d-object (pos tex &key (colour (gficl:make-vec '(1 1 1 1))))
  (make-instance
   '2d-object
   :meshes (list (get-asset 'quad))
   :diffuse (list tex)
   :model (get-2d-pos-matrix pos)
   :pos pos
   :colour colour))

(defun update-2d-object-pos (2d-obj new-pos)
  (with-slots (pos model) 2d-obj
    (setf pos new-pos)
    (setf model (get-2d-pos-matrix pos))))

(defclass 3d-object (object)
  ())
