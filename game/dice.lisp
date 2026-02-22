(in-package :game)

;;; dice

(defclass dice (2d-object)
  ((number :initarg :number :accessor dice-num)
   (chosen :initform nil :accessor chosen)
   (state :initform :offscreen :accessor state)
   (prev-state :initform :offscreen)
   (selected-pos :initarg :selected-pos)
   (rolled-pos :initform (make-2d-pos (gficl:make-vec '(100 100))
				      (gficl:make-vec '(40 40))))
   (offscreen-pos :initarg :offscreen-pos)
   (done :initform t :accessor donep)))

(defun dice-selectable (die)
  (with-slots (state prev-state done) die
    (or done
	(equalp state :selected)
	(and
	 (equalp state :rolled)))))

(defun get-die-diffuse (num)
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
     (6 (get-asset 'd6))))))

(defun make-dice (offscreen-pos selected-pos)
  (make-instance
   'dice
   :number 1
   :pos offscreen-pos
   :offscreen-pos offscreen-pos
   :selected-pos selected-pos
   :meshes (list (get-asset 'quad))
   :diffuse (get-die-diffuse 1)   
   :model (get-2d-pos-matrix offscreen-pos)))

(defun update-die-mat (die)
  (setf (slot-value die 'model)
	(get-2d-pos-matrix (slot-value die 'pos))))

(defun reset-die (die)
  (with-slots (state prev-state offscreen-pos pos chosen done) die
    (setf state :offscreen)
    (setf prev-state :offscreen)
    (setf chosen nil)
    (setf done nil)))

(defun toggle-select-die (die)
  (with-slots (chosen state) die
    (if (not (equalp state :offscreen))
	(progn
	  (setf chosen (not chosen))
	  (if chosen
	      (set-die-state die :selected)
	    (set-die-state die :rolled))))))

(defun rand-2d-pos (pos1 pos2)
  (make-2d-pos
   (interp-pos (+ 0.35 (random 0.5))
	       (slot-value pos1 'pos)
	       (slot-value pos2 'pos))
   (slot-value pos1 'size)
   :rotate (* pi (- (random 4.0) 4.0))))

(defun gen-roll-pos (die)
  (with-slots (rolled-pos offscreen-pos selected-pos) die
    (setf rolled-pos (rand-2d-pos offscreen-pos selected-pos))))

(defun roll-die (die)
  (with-slots (state offscreen-pos pos chosen done number diffuse-tex) die
    (setf state :rolled)
    (setf number (+ 1 (random 6)))
    (setf diffuse-tex (get-die-diffuse number))
    (gen-roll-pos die)
    (setf done nil)))

(defmethod update ((die dice) dt)
  (if (not (slot-value die 'done))
      (with-slots (state prev-state pos selected-pos rolled-pos offscreen-pos) die
	(let* ((target
		(ecase state
		       (:offscreen offscreen-pos)
		       (:rolled rolled-pos)
		       (:selected selected-pos)))
	       (speed (ecase state
			     (:offscreen 4)
			     (:rolled
			      (if (equalp prev-state :selected)
				  6 2))
			     (:selected 6))))
	  (destructuring-bind
	   (new-pos done?)
	   (interp-diff (* dt speed) pos target
			(not (equalp state :selected)))
	   (setf pos new-pos)
	   (setf (slot-value die 'done) done?))
	  (update-die-mat die)))))

(defun set-die-state (die new-state)
  (with-slots (state prev-state done) die
    (setf prev-state state)
    (setf state new-state)
    (setf done nil)))

(defun initial-dice-pos (i)
  (let ((x (+ 25 (* i 75))))
    (list
     (make-2d-pos
      (gficl:make-vec (list x -65))
      (gficl:make-vec '(50 50))
      :rotate 0)
     (make-2d-pos
      (gficl:make-vec (list x 150))
      (gficl:make-vec '(50 50))
      :rotate 0))))

(defun make-all-dice ()
  (loop for i from 0 to 4 collecting
	(destructuring-bind
	 (offscreen-pos selected-pos) (initial-dice-pos i)
	 (make-dice offscreen-pos selected-pos))))

;;; dice scene

(defclass dice-scene (scene-2d)
  ((selected :initform 0)
   (rerolls :initform 3 :accessor rerolls)
   (current-score :initform 0)
   (state :initform :to-roll :accessor state)
   (accept-input :initform nil :accessor accept-input)))

(defun make-dice-scene ()
  (let ((scene
	 (make-instance
	  'dice-scene
	  :cam-pos (gficl:make-vec '(0 0 0))
	  :objects (make-all-dice))))   
    scene))

(defun update-selected (scene)
  (with-slots (selected objects) scene
    (loop for o in objects do
	  (setf (slot-value o 'colour)
		(gficl:make-vec '(1 1 1 1))))
    (if (and (>= selected 0) (< selected (length objects))
	     (scene-dice-selectable scene))
	(let ((die (nth selected objects)))
	  (setf (slot-value die 'colour)
		(with-slots (state) die
		    (case state
			  (:rolled (gficl:make-vec '(0.6 0.1 0.1 1)))
			  (:offscreen (gficl:make-vec '(0.7 0.7 0.7 1)))
			  (:selected (gficl:make-vec '(0.7 0.7 0.7 1))))))))
    (progn
      (if (< selected 0) (setf selected (- (length objects) 1)))
      (if (>= selected (length objects)) (setf selected 0)))))

(defun select-dice (scene)
  (with-slots (selected objects) scene
    (if (and (>= selected 0) (< selected (length objects)))
      (toggle-select-die (nth selected objects)))))

(defun hightlighted-dice-selected? (scene)
  (with-slots (selected objects) scene
    (if (and (>= selected 0) (< selected (length objects)))
	(slot-value (nth selected objects) 'chosen))))

(defun scene-dice-selectable (scene)
  (let ((done t))
    (loop for die in (slot-value scene 'objects)
	  do (if (not (dice-selectable die))
		 (setf done nil)))
    (and done (accept-input scene) (> (rerolls scene) 0))))

(defun scene-dice-done (scene)
  (let ((done t))
    (loop for die in (slot-value scene 'objects)
	  do (if (not (donep die))
		 (setf done nil)))
    done))

(defmethod update-scene ((scene dice-scene) dt)
  (with-slots (selected rerolls state objects) scene
    (let ((current-selected (hightlighted-dice-selected? scene)))
      (cond ((scene-dice-selectable scene)
	     (if (or (gficl:key-pressed :a) (gficl:key-pressed :left))
		 (setf selected (- selected 1)))
	     (if (or (gficl:key-pressed :d) (gficl:key-pressed :right))
		 (setf selected (+ selected 1)))
	     (if
		 (or
		  (and current-selected
		       (or (gficl:key-pressed :up)
			   (gficl:key-pressed :w)))
		  (and (not current-selected)
		       (or (gficl:key-pressed :down)
			   (gficl:key-pressed :s))))
		 (select-dice scene))
	     (if (and (equalp state :rolled)
		      (not current-selected)
		      (or (gficl:key-pressed :up) (gficl:key-pressed :w)))
		 (if (> rerolls 0)
		     (progn (reset-unselected-dice scene)))
	       (if (and (equalp state :to-roll)
			(scene-dice-done scene))
		   (progn
		     (setf rerolls (- rerolls 1))
		     (roll-scene scene))))
	     (if (and (gficl:key-pressed :space)
		      (< (rerolls scene) 3)
		      (equalp state :rolled))
		 (setf (rerolls scene) 0)))))
    (loop for die in objects do
	  (update die dt))
    (if (and (equalp state :rolled) (scene-dice-done scene) (= rerolls 0))
	(setf state :finished)))
  
  (update-selected scene)
  (call-next-method))

(defun dice-finished (scene)
  (equalp (slot-value scene 'state)
	  :finished))

(defun reset-unselected-dice (scene)
  (setf (state scene) :to-roll)
  (with-slots (objects) scene
    (loop for die in objects for i from 0 do
	  (if (not (slot-value die 'chosen))
	      (reset-die die)))))

(defun reset-dice (scene)
  (with-slots (objects rerolls state) scene
    (setf rerolls 3)
    (loop for die in objects do
	  (reset-die die))
    (setf state :to-roll)))

(defun roll-scene (scene)
  (with-slots (objects state) scene
    (loop for die in objects do
	  (if (equalp (slot-value die 'state) :offscreen)
	      (roll-die die)))
    (setf state :rolled)))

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

(defun face-value (nums)
  (loop for i in nums summing i))

(defun score-num (nums)
  (let ((seen-3 nil) (seen-2 nil))
    (loop for i from 1 to 6 maximize
	  (let ((count (count i nums)))
	    (case count
		  (5 (+ *5-kind* (face-value nums)))
		  (4 (+ *4-kind* (face-value nums)))
		  (t
		   (if (= count 3) (setf seen-3 t))
		   (if (= count 2) (setf seen-2 t))
		   (if (and seen-3 seen-2)
		       (+ *full-house* (face-value nums))
		     (* i (count i nums)))))))))

(defun roll-done (scene)
  (let ((done t))
    (loop for die in (slot-value scene 'objects)
	  do (if (or (not (donep die)))
		 (setf done nil)))
    done))

(defun score (scene)
  (if (roll-done scene)
      (slot-value scene 'current-score)
    (let ((nums
	   (loop for o in (slot-value scene 'objects)
		 if (not (equalp :offscreen (slot-value o 'state))) collecting (dice-num o)))
	  (score 0))
      (setf nums (sort nums '<))
      (setf score (max score (score-straight nums)))
      (setf score (max score (score-num nums)))
      (setf (slot-value scene 'current-score) score)
      score)))
