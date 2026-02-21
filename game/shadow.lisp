(in-package :game)

;;; variance shadow map shader

(defclass vsm-shader (shader) ())

(defmethod reload ((s vsm-shader))
  (shader-reload-files
   (s (#p"basic.vs" #p"vsm.fs")
      :folder (shader-subfolder #p"shadow/"))
   shader))

(defmethod shader-scene-props ((obj vsm-shader) (scene scene-3d))
  (with-slots (light-vp) scene
    (gficl:bind-matrix
     (slot-value obj 'shader)
     "viewproj" light-vp)))

(defmethod draw ((obj vsm-shader) scenes)
  (gl:enable :depth-test :cull-face)
  (call-next-method))

;;; shadow pass

(defclass vsm-pass (pass) ())

(defun make-vsm-pass ()
  (make-instance 'vsm-pass
    :shaders (list (make-instance 'vsm-shader))
    :description
    (make-framebuffer-description
     (list (gficl:make-attachment-description
	    :type              :texture
	    :internal-format   :rgba32f :wrap :clamp-to-border)
	   (gficl:make-attachment-description
	    :position :depth-attachment))
     :samples (gficl:msaa-samples +msaa-samples+))))

(defmethod resize :after ((obj vsm-pass) (w integer) (h integer))
  (gl:bind-texture :texture-2d (get-pass-texture obj))
  (gl:tex-parameter :texture-2d :texture-min-filter :linear)
  (gl:tex-parameter :texture-2d :texture-mag-filter :linear))

(defmethod draw :after ((obj vsm-pass) scenes)
  (gl:bind-texture :texture-2d (get-pass-texture obj))
  (gl:generate-mipmap :texture-2d))


;;; shadow blur


(defclass shadow-blur-shader (post-shader) ())

(defmethod reload ((s shadow-blur-shader))
  (compute-shader-reload-files (s #p"blur.cs") shader
    (gl:uniformi (gficl:shader-loc shader "buff") 1)))

(defmethod draw ((s shadow-blur-shader) (scene post-scene))
  (let ((target-tex (get-post-tex scene :blur :color-attachment0)))
    (gl:active-texture :texture0)
    (gl:bind-texture :texture-2d target-tex)
    (gl:bind-image-texture 0 target-tex 0 nil 0 :write-only :rgba32f))
  (gl:active-texture :texture1)
  (gl:bind-texture :texture-2d (get-post-tex scene :shadow :color-attachment0))
  (%gl:dispatch-compute +shadow-w+ +shadow-h+ 1)
  (%gl:memory-barrier '(:shader-image-access-barrier)))

(defclass shadow-blur-pass (post-pass) ())

(defun make-shadow-blur-pass ()
  (make-instance
   'shadow-blur-pass
   :shaders (list (make-instance 'shadow-blur-shader))
   :description (make-framebuffer-description
		 (list (gficl:make-attachment-description :type :texture
							  :internal-format :rgba32f)))))

