(in-package :game)

;;; dice

(defclass dice (2d-object)
  ((number :initarg :number :accessor dice-num)
   (chosen :initform nil :accessor chosen)
   (state :initform :offscreen :accessor state)
   ))

(defun make-dice (num pos)
  (make-instance
   'dice
   :number num
   :pos pos
   :meshes (list (get-asset 'quad))
   :diffuse
   (list
    (cons
     :tex
     (ecase
      num
      (1 (get-asset 'd1))
      (2 (get-asset 'd2))
      (3 (get-asset 'd3))
      (4 (get-asset 'd4))
      (5 (get-asset 'd5))
      (6 (get-asset 'd6)))))
   :model (get-2d-pos-matrix pos)))

;;; dice scene

(defclass dice-scene (scene-2d)
  ((selected :initform 0)
   (rerolls :initform 0)))

(defun make-dice-scene ()
  (let ((scene
	  (make-instance
	   'dice-scene
	   :cam-pos (gficl:make-vec '(0 0 0))
	   :objects (list))))    
    scene))

(defun update-selected (scene)
  (with-slots (selected objects) scene
    (loop for o in objects do
	  (setf (slot-value o 'colour)
		(if (chosen o)
		    (gficl:make-vec '(0 1 1 1))
		  (gficl:make-vec '(1 1 1 1)))))
    (if (and (>= selected 0) (< selected (length objects)))
	(setf (slot-value (nth selected objects) 'colour)
	      (gficl:make-vec '(1 0 0 1))))
    (progn
      (if (< selected 0) (setf selected (- (length objects) 1)))
      (if (>= selected (length objects)) (setf selected 0)))))

(defun select-dice (scene)
  (with-slots (selected objects) scene
    (if (and (>= selected 0) (< selected (length objects)))
	(with-slots (chosen)
	    (nth selected objects)			      
	    (setf chosen (not chosen))))))

(defmethod update-scene ((scene dice-scene) dt)
  (with-slots (selected rerolls) scene
    (gficl:map-keys-pressed
     (:r (if (> rerolls 0)
	     (progn (reroll-dice scene)
		    (setf rerolls (- rerolls 1)))
	   (gen-dice scene)))
     (:a (setf selected (- selected 1)))
     (:d (setf selected (+ selected 1)))
     (:space (select-dice scene))
     (:s (print (score scene)))))
  (update-selected scene)
  (call-next-method))

(defun rand-dice (vec)
  (make-dice (+ (random 6) 1) vec))

(defun rand-pos (i)
  (let ((x (+ 25 (* i 75))))
    (make-2d-pos 
     (gficl:make-vec (list (+ x (- (random 30) 15)) (random 150)))
     (gficl:make-vec '(50 50))
     :rotate (* pi (random 2.0)))))

(defun reroll-dice (scene)
  (with-slots (objects) scene
    (setf objects
	  (loop for d in objects for i from 0 collecting
		(if (slot-value d 'chosen)
		    d
		  (rand-dice (rand-pos i)))))))

(defun gen-dice (scene)
  (with-slots (objects rerolls) scene
    (setf rerolls 2)
    (setf objects
	  (loop for i from 0 to 4 collecting
		(rand-dice (rand-pos i))))))

(defun score-straight (nums)
  (let ((len 1) (prev -1) (largest 0))
    (loop for n in nums do
	  (progn
	    (if (= n (+ prev 1))
		(setf len (+ len 1))
	      (if (not (= n prev))
		(progn
		  (setf largest (max largest len))
		  (setf len 1))))
	    (setf prev n)))
    (let ((straight (max largest len)))
      (if (= straight 4) *small-straight*
	(if (= straight 5) *large-straight*
	  0)))))

(defun score-num (nums)
  (let ((seen-3 nil) (seen-2 nil))
    (loop for i from 1 to 6 maximize
	  (let ((count (count i nums)))
	    (case count
		  (5 *5-kind*)
		  (4 *4-kind*)
		  (t
		   (if (= count 3) (setf seen-3 t))
		   (if (= count 2) (setf seen-2 t))
		   (if (and seen-3 seen-2)
		       *full-house*
		     (* i (count i nums)))))))))

(defun score (scene)
  (let ((nums
	 (loop for o in (slot-value scene 'objects) collecting (dice-num o)))
	(score 0))
    (setf nums (sort nums '<))
    (setf score (max score (score-straight nums)))
    (setf score (max score (score-num nums)))))
