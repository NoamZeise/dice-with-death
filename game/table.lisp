(in-package :game)

(defclass game-obj ()
  ((objects :initarg :objects)))

(defmethod draw ((game-obj game-obj) (shader shader))
	   (with-slots (objects) game-obj
	     (loop for obj in objects do (draw shader obj))))

(defclass scales (game-obj)
  ())

(defun make-scales (pos)
  (make-instance
   'scales
   :objects
   (list
    (make-object
     (get-asset 'scale-end)
     (gficl:*mat (gficl:translation-matrix pos)
		 (object-matrix '(1.1 2.1 0.8) '(0.2 0.2 0.2))))
    (make-object
     (get-asset 'scale-end)
     (gficl:*mat (gficl:translation-matrix pos)
		 (object-matrix '(1.7 2.1 0.8) '(0.2 0.2 0.2))))
    (make-object
     (get-asset 'scale-base)
     (gficl:*mat
      (gficl:translation-matrix pos)
      (object-matrix '(1.4 1.55 0.8) '(0.15 0.15 0.15)))))))
