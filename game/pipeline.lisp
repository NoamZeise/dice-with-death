(in-package :game)

;;; shader

(defclass 3d-shader (normals-cam-shader)
  ((shadow-map)
   (dice-map)))

(defun set-maps (shader shadow dice)
  (setf (slot-value shader 'shadow-map) shadow)
  (setf (slot-value shader 'dice-map) dice))

(defmethod reload ((s 3d-shader))
	   (shader-reload-files
	    (s (#p"standard.vs" #p"3d.fs") :folder (shader-subfolder #p"3d/"))
	    shader
	    (gl:uniformi (gficl:shader-loc shader "tex") 0)
	    (gl:uniformi (gficl:shader-loc shader "shadow_map") 1)))

(defmethod draw ((obj 3d-shader) scene)
  (gl:enable :depth-test :cull-face)
  (gl:active-texture :texture1)
  (gl:bind-texture :texture-2d (slot-value obj 'shadow-map))
  (call-next-method))

(defmethod draw ((obj play-mat) (shader 3d-shader))
  (with-slots (meshes model normal) obj
    (shader-model-props shader (list (cons :model model)
				     (cons :normal normal)))
    (with-slots (dice-map) shader
      (let ((mesh-props (list
			 (cons :diffuse dice-map))))
	(if (listp meshes)
	    (loop for mesh in meshes do
		  (progn
		    (shader-mesh-props shader mesh-props)
		    (gficl:draw-vertex-data mesh)))
	  (progn
	    (shader-mesh-props shader mesh-props)
	    (gficl:draw-vertex-data meshes)))))))

(defmethod shader-mesh-props ((obj 3d-shader) props)
  (let ((dt (cdr (assoc :diffuse props)))
	(col (cdr (assoc :colour props))))
    (gl:active-texture :texture0)
    (with-slots (shader) obj
      (cond (dt
	     (gficl:bind-vec shader "object_colour"
			     (gficl:make-vec '(0 0 0 0)))
	     (gl:bind-texture :texture-2d dt)
	     ;;(gficl:bind-gl (if (listp dt) (car dt) dt))
	     )
	    (t
	     (gficl:bind-vec shader "object_colour" col)
	     ;;(gficl:bind-gl (car (get-asset 'uv)))
		      )))))

(defmethod shader-scene-props ((obj 3d-shader) (scene main-scene))
  (call-next-method)
  (with-slots (light-vp light-intensity dark-intensity) scene
    (gficl:bind-matrix (slot-value obj 'shader) "shadow_vp" light-vp)
    (gl:uniformf (gficl:shader-loc (slot-value obj 'shader) "light_intensity") light-intensity)
    (gl:uniformf (gficl:shader-loc (slot-value obj 'shader) "dark_intensity") dark-intensity)))

;;; colour pass

(defclass 3d-pass (pass) ())

(defun make-3d-pass ()
  (make-instance '3d-pass
     :shaders (list (make-instance '3d-shader))
     :description
     (make-framebuffer-description
      (list (gficl:make-attachment-description :type :texture)
	    (gficl:make-attachment-description :position :depth-attachment))
      :samples (gficl:msaa-samples +msaa-samples+))
     :clear-colour '(0.2 0.1 0.3 0.0)))

;; shader for 2d quads

(defclass 2d-shader (shader) ())

(defmethod reload ((s 2d-shader))
  (shader-reload-files (s (#p"2d.vs" #p"2d.fs") :folder (shader-subfolder #p"2d/")) shader
    (gl:uniformi (gficl:shader-loc shader "tex") 0)))

(defmethod draw ((s 2d-shader) scene)
  (gl:enable :depth-test :blend)
  (gl:blend-func :src-alpha :one-minus-src-alpha)
  (gl:active-texture :texture0)
  (call-next-method))

(defmethod shader-scene-props ((s 2d-shader) (scene scene-2d))
	   (with-slots (shader) s
	     (with-slots (view-projection) scene
	       (gficl:bind-matrix shader "view_projection" view-projection))))

(defmethod shader-mesh-props ((s 2d-shader) props)
  (with-slots (shader) s
    (gficl:bind-vec shader "obj_colour"
		     (cdr (assoc :colour props)))
    (let ((tex (cdr (assoc :diffuse props))))
      (ecase (car tex)
	     (:tex (gficl:bind-gl (cadr tex)))
	     (:id (gl:bind-texture :texture-2d (cdr tex)))))))

;; 2d pass

(defclass 2d-pass (pass) ())

(defun make-2d-pass ()
  (make-instance
   '2d-pass
   :shaders
   (list (make-instance '2d-shader))
   :clear-colour '(0.4 0.3 0.2 0)
   :description
   (make-framebuffer-description
    (list (gficl:make-attachment-description :type :texture)
	  (gficl:make-attachment-description :position :depth-attachment)))
   :samples (gficl:msaa-samples +msaa-samples+)))

;;; post scene / shader

(defclass main-post-scene (post-scene)
  ())

(defclass main-post-shader (post-shader) ())

(defmethod reload ((s main-post-shader))
  (shader-reload-files (s (#p"post.vs" #p"post.fs") :folder (shader-subfolder #p"post/")) shader
    (gl:uniformi (gficl:shader-loc shader "screen_tex") 0)
    (gl:uniformi (gficl:shader-loc shader "mt") 1)))

(defmethod shader-scene-props ((s main-post-shader) (scene post-scene))
  (with-slots (shader) s
    (gl:clear-color 0 0 0 0)
    (gl:bind-framebuffer :framebuffer 0)
    (gl:viewport 0 0 (gficl:window-width) (gficl:window-height))
    (gl:disable :multisample :depth-test :cull-face)
    (gl:clear :color-buffer-bit)
    (gficl:bind-matrix shader "transform" (slot-value scene 'transform))
    (gl:active-texture :texture0)
    (gl:bind-texture :texture-2d (get-post-tex scene :3d :color-attachment0))
    (gl:active-texture :texture1)
    (gl:bind-texture :texture-2d (get-post-tex scene :mt :color-attachment0))))


;; Metatex

;;; Metatexture Pass

(defclass metatexture-shader (normals-shader) ())

(defmethod reload ((s metatexture-shader))
  (shader-reload-files (s (#p"mt.vs" #p"mt.fs")
			  :folder (shader-subfolder #p"metatexture/"))
		       shader
    (gl:uniformi (gficl:shader-loc shader "tex") 0)
    (gficl:bind-vec shader "tex_dim"
		    (list (getf (cdr (get-asset 'metatexture-noise)) :width)
			  (getf (cdr (get-asset 'metatexture-noise)) :height)))))

(defmethod draw ((obj metatexture-shader) scene)
  (gl:enable :depth-test :cull-face)
  (gl:active-texture :texture0)
  (gficl:bind-gl (car (get-asset 'metatexture-noise)))
  (call-next-method))

(defclass metatexture-pass (pass)
  ((clear-colour :initform '(0.5 0.5 0.5 0.0))))

(defun make-metatexture-pass ()
  (make-instance
   'metatexture-pass
   :shaders (list (make-instance 'metatexture-shader))
   :description
   (make-framebuffer-description
    (list (gficl:make-attachment-description :type :texture)
	  (gficl:make-attachment-description :position :depth-attachment))
    :samples 16)))

;;; main pipeline

(defclass main-pipeline (pipeline)
  ((post-scene :initarg :post-scene :type main-post-scene)))

(defun make-main-pipeline (target-w target-h)
  (let ((3d-pass (make-3d-pass))
	(2d-pass (make-2d-pass))
	(shadow-pass (make-vsm-pass))
	(metatexture-pass (make-metatexture-pass))
	(post-scene
	 (make-instance 'main-post-scene
			:target-width target-w
			:target-height target-h)))
    (resize 3d-pass target-w target-h)
    (resize metatexture-pass target-w target-h)
    (resize 2d-pass +dice-game-w+ +dice-game-h+)
    (resize shadow-pass +shadow-w+ +shadow-h+)
    (with-slots (shaders) 3d-pass
      (set-maps
       (car shaders)
       (get-pass-texture shadow-pass)
       (get-pass-texture 2d-pass)))
    (set-post-texs
     post-scene
     (list (cons :2d (get-textures 2d-pass))
	   (cons :3d (get-textures 3d-pass))
	   (cons :shadow (get-textures shadow-pass))
	   (cons :mt (get-textures metatexture-pass))))
    (make-instance 'main-pipeline
		   :passes (list (cons :3d 3d-pass)
				 (cons :2d 2d-pass)
				 (cons :shadow shadow-pass)
				 (cons :mt metatexture-pass))
		   :shaders (list (cons :post (make-instance 'main-post-shader)))
		   :post-scene post-scene)))

(defmethod resize ((pl main-pipeline) w h)
	   (resize (slot-value pl 'post-scene) w h))

(defmethod draw ((pl main-pipeline) scenes)
  (draw (get-pass pl :2d) (get-scene scenes :2d))
  (draw (get-pass pl :shadow) (get-scene scenes :3d))
  (draw (get-pass pl :3d) (get-scene scenes :3d))
  (draw (get-pass pl :mt) (get-scene scenes :3d))
  (draw (get-shader pl :post) (slot-value pl 'post-scene))
  ;; (gficl:blit-framebuffers
  ;;  (get-final-framebuffer (get-pass pl :2d)) nil
  ;;  (gficl:window-width) (gficl:window-height))
  )
