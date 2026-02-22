(in-package :game)

(defclass game-obj ()
  ((objects :initarg :objects)))

(defmethod draw ((game-obj game-obj) (shader shader))
  (with-slots (objects) game-obj
    (loop for obj in objects do (draw shader obj))))

(defclass scales (game-obj)
  ((left-scale :initarg :left-scale)
   (right-scale :initarg :right-scale)
   (heart :initarg :heart)
   (total-shift :initform 0)
   (desired-shift :initform -0.05)))

(defun make-scales (pos colour)
  (let* ((ls (make-object
	     (get-asset 'scale-end)
	     (gficl:*mat
	      (gficl:translation-matrix pos)
	      (object-matrix '(1.1 2.1 0.8) '(0.2 0.2 0.2)))
	     :colour colour))
	(rs (make-object
	     (get-asset 'scale-end)
	     (gficl:*mat
	      (gficl:translation-matrix pos)
	      (object-matrix '(1.7 2.1 0.8) '(0.2 0.2 0.2)))
	     :colour colour))
	(heart (make-object
		(get-asset 'heart)
		(gficl:*mat
		 (object-matrix '(1.1 1.8 -0.15) '(0.08 0.08 0.08))
		 (gficl:make-matrix-from-data
		  '((0 0 1 0)
		    (0 1 0 0)
		    (-1 0 0 0)
		    (0 0 0 1))))
		:colour (gficl:make-vec '(0.6 0.1 0.3 1.0))))
	(scales
	     (make-instance
	      'scales
	      :left-scale ls
	      :right-scale rs
	      :heart heart
	      :objects
	      (list
	       ls rs heart
	       (make-object
		(get-asset 'scale-base)
		(gficl:*mat
		 (gficl:translation-matrix pos)
		 (object-matrix '(1.4 1.55 0.8) '(0.15 0.15 0.15)))
		:colour colour)
	       (make-object
		(get-asset 'feather)
		(gficl:*mat
		 (object-matrix '(1.7 1.78 -0.15) '(0.12 0.12 0.12))
		 (gficl:make-matrix-from-data
		  '((0 0 1 0)
		    (0 1 0 0)
		    (-1 0 0 0)
		    (0 0 0 1))))
		:colour (gficl:make-vec '(1 1 1 1)))))))
    scales))

(defun translate-game-obj (obj translate)
  ())

(defun shift-scale-end (end amount)
  (with-slots (model) end
    (update-model
     end
     (gficl:*mat
      (gficl:translation-matrix (list 0 amount 0))
      model))))

(defun shift-scales (scene amount)
  (with-slots (left-scale right-scale heart total-shift objects) scene
    (if (or (and (> amount 0) (< total-shift 0.1))
	    (and (< amount 0) (> total-shift -0.1)))
	(progn
	  (setf total-shift (+ amount total-shift))
	  (shift-scale-end left-scale amount)
	  (shift-scale-end heart amount)
	  (shift-scale-end right-scale (- amount))
	  (loop for feather in (subseq objects 4) do
		(shift-scale-end feather (- amount)))))))

(defun add-feather (scales)
  (with-slots (objects desired-shift) scales
    (setf objects
	  (append objects
		  (list
		   (make-object
		    (get-asset 'feather)
		    (gficl:*mat
		     (gficl:translation-matrix '(0 0.05 0))
		     (slot-value (car (last objects)) 'model))
		    :colour (gficl:make-vec '(1 1 1 1))))))
    (setf desired-shift (+ desired-shift 0.02))))

(defun reduce-heart (scales)
  (with-slots (heart desired-shift) scales
    (with-slots (model) heart
      (update-model
       heart
       (gficl:*mat
	model
	(gficl:scale-matrix '(1.2 1.2 1.2))))
      (setf desired-shift (- desired-shift 0.05)))))

(defun game-over-scales (scales)
  (< (slot-value scales 'desired-shift) -0.1))

(defun feathers (scales)
  (- (length (slot-value scales 'objects)) 4))

(defmethod update ((s scales) dt)
  (with-slots (total-shift desired-shift) s
    (if (not (> 0.01 (abs (-  total-shift desired-shift))))
	(shift-scales s (* 0.02 dt (signum (- desired-shift total-shift)))))))

(defclass play-mat (object)
  ())

(defun make-play-mat (model-matrix)
  (let ((model (make-instance 'play-mat :meshes (get-asset 'plane))))
    (update-model model model-matrix)
    model))

(defclass coin (object)
  ((start-pos :initarg :start-pos)
   (current-pos :initarg :current-pos)
   (final-pos :initarg :final-pos)
   (state :initform :fixed)
   (base-mat :initarg :base-mat)))

(defun make-coin (matrix start-pos final-pos
			 &optional
			 (mesh 'coin)
			 (colour (gficl:make-vec '(0.7 0.7 0.1 1.0))))
  (let ((coin (make-instance
	       'coin
		:start-pos start-pos
		:current-pos start-pos
		:base-mat matrix
		:meshes (list (get-asset mesh))	       
		:final-pos final-pos
		:colour colour)))
    (update-coin-pos coin)
    coin))

(defun activate-coin (coin state)
  (setf (slot-value coin 'state) state))

(defun reset-coin (coin)
  (setf (slot-value coin 'state) :fixed)
  (setf (slot-value coin 'current-pos) (slot-value coin 'start-pos))
  (update-coin-pos coin))

(defun update-coin-pos (coin)
  (with-slots (base-mat current-pos) coin
    (update-model
     coin
     (gficl:*mat (gficl:translation-matrix current-pos)
		 base-mat))))

(defmethod update ((coin coin) dt)
	   (with-slots (state) coin
	     (if (not (equalp state :fixed))
		 (with-slots (current-pos start-pos final-pos) coin
		   (let ((goal (if (equalp state :up)
				   start-pos final-pos)))
		     (let* ((dir (gficl:-vec goal current-pos))
			    (sz (gficl:magnitude dir)))
		       (if (> sz 0.01)
			   (progn
			     (setf current-pos
				   (gficl:+vec
				    current-pos
				    (gficl:*vec
				     (* dt 5)
				     dir)))
			     (update-coin-pos coin))
			 (setf state :fixed))))))))

(defclass score (game-obj)
  ((score :initform 0)))

(defun make-score (mat)
  (make-instance
   'score
   :objects
   (loop for i from 0 to 19 nconcing
	 (loop for j from 0 to 4 collecting
	       (let ((x (* j 0.1))
		     (y (* i 0.022)))
		 (make-coin
		  mat
		  (gficl:make-vec (list 0 (+ y 3) x))
		  (gficl:make-vec (list 0 (+ y 0) x))))))))

(defun set-coins (score-obj new-score)
  (with-slots (score objects) score-obj
    (cond
     ((> new-score (length objects)) (print :bad-score-bounds))
     ((< new-score 0) (print :bad-score-bounds))
     ((= score new-score) ())
     ((> score new-score)
      (loop for o in (subseq objects new-score score) do
	    (activate-coin o :up))
      (setf score new-score))
     ((< score new-score)
      (loop for o in (subseq objects score new-score) do
	    (activate-coin o :down))
      (setf score new-score)))))

(defmethod update ((score score) dt)
  (loop for o in (slot-value score 'objects) do
	(update o dt)))


(defclass rerolls (game-obj)
  ((score :initform 0)))

(defun make-rerolls (mat)
  (make-instance
   'rerolls
   :objects
   (loop for i from 0 to 2 collecting
	 (let ((x (* i 0.1)))
	   (make-coin
	    mat
	    (gficl:make-vec (list x 3 0))
	    (gficl:make-vec (list x 0 0))
	    'reroll
	    (gficl:make-vec '(0.2 0.1 0.4 1.0)))))))

(defun set-rerolls (score-obj new-score)
  (with-slots (score objects) score-obj
    (cond
     ((> new-score (length objects)) (print :bad-score-bounds))
     ((< new-score 0) (print :bad-score-bounds))
     ((= score new-score) ())
     ((> score new-score)
      (loop for o in (subseq objects new-score score) do
	    (activate-coin o :up))
      (setf score new-score))
     ((< score new-score)
      (loop for o in (subseq objects score new-score) do
	    (activate-coin o :down))
      (setf score new-score)))))

(defmethod update ((rerolls rerolls) dt)
  (loop for o in (slot-value rerolls 'objects) do
	(update o dt)))

