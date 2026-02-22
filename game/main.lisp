(in-package :game)

(defun run ()
  (setf trivial-main-thread:*on-error* #'invoke-debugger)
  (trivial-main-thread:with-body-in-main-thread () (program)))

(defun program ()
  (gficl:with-window
   (:title "game"
	   :resize-callback #'resize-callback
	   :opengl-version-major 4
	   :opengl-version-minor 6)
   (setup)
   (loop until (gficl:closedp)
	 do (update-step)
	 do (render))
   (cleanup)))

(defun load-assets ()
  (setup-asset-table)
  (load-model 'cone #p"cone.obj")
  (load-model 'plane #p"plane.obj")
  (load-model 'table #p"table.obj")
  (load-model 'lamp #p"lamp.obj")
  (load-model 'scale-end #p"scale-end.obj")
  (load-model 'scale-base #p"scale-base.obj")
  (load-model 'anubis #p"anubis.obj")
  (load-model 'heart #p"heart.obj")
  (load-model 'feather #p"feather.obj")
  (load-model 'coin #p"coin.obj")
  (load-model 'reroll #p"reroll.obj")
  (load-image 'd1 #p"assets/dice1.png")
  (load-image 'd2 #p"assets/dice2.png")
  (load-image 'd3 #p"assets/dice3.png")
  (load-image 'd4 #p"assets/dice4.png")
  (load-image 'd5 #p"assets/dice5.png")
  (load-image 'd6 #p"assets/dice6.png")
  (load-image 'metatexture-noise #p"assets/noise.png")
  (add-asset
   'quad
   (gficl:make-vertex-data
    (gficl:make-vertex-form
     (list (gficl:make-vertex-slot 2 :float)))
    '(((0 0)) ((1 0)) ((1 1)) ((0 1)))
    '(0 3 2 2 1 0))))

(defun create-pipelines ()
  (setf *main-pipeline* (make-main-pipeline +target-w+ +target-h+))
  (resize-callback (gficl:window-width) (gficl:window-height)))

(defun create-scenes ()
  (setf *scenes* (make-scenes)))

(defun setup ()
  (init-watched)
  (load-assets)
  (setf *signal-fn* nil)
  (create-scenes)
  (create-pipelines)
  (gl:enable :depth-test)
  ;(glfw:swap-interval 0) ; disable vsync - better for checking performance
  (gl:front-face :cw)
  (gl:cull-face :front))

(defun cleanup-pipelines ()
  (free *main-pipeline*))
  
(defun cleanup ()
  (cleanup-pipelines)
  (cleanup-assets))

(defun resize-callback (w h)
  ;;(resize *scenes* w h)
  (resize *main-pipeline* w h))

(defun update-step ()
  (gficl:with-update (dt)
    (gficl:map-keys-pressed
     ;; Controls
     (:escape (glfw:set-window-should-close))
     (:f (gficl:toggle-fullscreen t))
     (:n (signal-recreate-scenes)))
    ;; Update Scenes
    (update *scenes* dt)
    ;; Handle Signals
    (cond (*signal-fn*
	   (funcall *signal-fn*)
	   (setf *signal-fn* nil)))
    (cond ((process-watched)
	   (reload *main-pipeline*)
	   (set-all-unmodified)))))

(defun render ()
  (gficl:with-render
   (draw *main-pipeline* *scenes*)))

;;; signal running process from repl

(defun signal-quit ()
  (glfw:set-window-should-close))

(defun signal-reload ()
  "manually trigger shader reload"
  (set-all-modified))

(defun signal-fn-lambda (fn)
  (setf *signal-fn* fn))

(defmacro signal-fn (&body body)
  "call fn during next update loop"
  `(signal-fn-lambda (function (lambda () ,@body))))

(defun signal-recreate-scenes ()
  (signal-fn (create-scenes)))

(defun signal-recreate-pipelines ()
  (signal-fn (cleanup-pipelines) (create-pipelines)))

;;; global variables

(defparameter *scenes* nil)
(defparameter *main-pipeline* nil)
(defparameter *signal-fn* nil)
