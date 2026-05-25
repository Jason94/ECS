(cl:in-package :cl-user)

(defpackage :ecs/raylib
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-library/classes
   #:coalton-library/monad/environment
   #:coalton-library/experimental/do-control-core
   #:io/monad-io
   #:io/term
   #:io/simple-io
   #:ecs
   #:ecs/utils
   #:ecs/common-components
   #:ecs/vectors
   #:ecs/animations
   )
  (:import-from #:coalton-library/experimental/do-control-loops
   #:do-foreach
   )
  (:import-from #:coalton-library/math/real
   #:round)
  (:local-nicknames
   (:sym #:coalton-library/symbol)
   (:l   #:coalton-library/list)
   (:opt #:coalton-library/optional)
   (:t #:coalton-library/types)
   (:hm #:coalton-library/hashmap)
   (:r #:coalton-library/result)
   (:rl  #:raylib)
   (:v #:3d-vectors)
   )
  (:export
   ;;;
   ;;; Raylib Wrapper
   ;;;
   #:RlRectangle
   #:rl-rect
   #:rl-r-x
   #:rl-r-y
   #:rl-r-w
   #:rl-r-h

   #:Color
   #:color

   #:Texture
   #:texture-width
   #:texture-height
   #:RenderTexture
   #:NPatchInfo
   #:NPatchLayout
   #:make-npatch-info
   #:Image
   #:TextureFilter
   #:TextureWrap
   #:load-texture
   #:load-texture-from-image
   #:load-render-texture
   #:unload-texture
   #:unload-render-texture
   #:update-texture
   #:update-texture-rec
   #:gen-texture-mipmaps
   #:set-texture-filter
   #:set-texture-wrap
   #:draw-texture
   #:draw-texture-v
   #:draw-texture-ex
   #:draw-texture-rec
   #:draw-texture-pro
   #:draw-texture-n-patch

   #:WindowConfig
   #:with-window
   #:do-with-window
   #:window-should-close
   #:window-should-not-close

   #:show-cursor
   #:hide-cursor
   #:cursor-hidden?
   #:cursor-on-screen?

   #:Key
   #:KeyRight
   #:KeyLeft
   #:KeyUp
   #:KeyDown
   #:KeyEnter
   #:KeySpace
   #:is-key-pressed
   #:is-key-down
   #:is-key-released

   #:with-drawing
   #:do-with-drawing
   #:clear-background

   #:draw-fps
   #:draw-text

   #:draw-circle
   #:draw-circle-lines
   #:draw-circle-v
   #:draw-circle-lines-v
   #:draw-triangle
   #:draw-triangle-lines
   #:draw-triangle-v
   #:draw-triangle-lines-v
   #:draw-rectangle
   #:draw-rectangle-lines
   #:draw-rectangle-v
   #:draw-rectangle-lines-v
   #:draw-rectangle-rec
   #:draw-rectangle-lines-rec

   #:Camera2D
   #:make-camera2d
   #:camera2d-offset_
   #:camera2d-target_
   #:camera2d-rotation_
   #:camera2d-zoom_
   #:set-camera2d-offset_
   #:set-camera2d-target_
   #:set-camera2d-rotation_
   #:set-camera2d-zoom_
   #:with-camera2d_
   #:do-with-camera2d_

   #:check-collision-circles
   #:check-collision-circle-line
   #:check-collision-lines
   #:check-collision-rects
   #:check-collision-circle-rec
   #:get-collision-rec
   #:get-collision-pt

   #:get-frame-time
   #:get-time

   #:init-audio-device
   #:close-audio-device
   #:audio-device-ready?
   #:set-master-volume
   #:get-master-volume

   #:Sound
   #:load-sound
   #:unload-sound
   #:play-sound
   #:pause-sound
   #:stop-sound
   #:resume-sound
   #:set-sound-volume
   #:set-sound-pitch
   #:set-sound-pan

   #:Music
   #:load-music-stream
   ;; #:is-music-valid?
   #:update-music-stream
   #:unload-music-stream
   #:play-music-stream
   #:pause-music-stream
   #:stop-music-stream
   #:resume-music-stream

   ;;;
   ;;; ECS Integration
   ;;;
   #:initialize-camera
   #:camera2d-offset
   #:camera2d-target
   #:camera2d-rotation
   #:camera2d-zoom
   #:set-camera2d-offset
   #:set-camera2d-target
   #:set-camera2d-rotation
   #:set-camera2d-zoom
   #:with-camera2d
   #:do-with-camera2d

   #:TextureMap
   #:textureMapStore
   #:LoadTextureErr
   #:TextureAlreadyFound
   #:load-and-store-texture
   #:load-and-store-texture#
   #:get-texture
   #:get-texture#
   #:unstore-texture
   #:unstore-all-textures

   #:Shape
   #:Circle
   #:Triangle
   #:Rectangle
   #:shapes-collide?

   #:DrawMode
   #:Fill
   #:Outline
   #:DrawShape
   #:DrawShapeStore
   #:DrawTexture
   #:CompositeShape
   #:draw-shape
   #:draw-all-shapes

   #:BoundingShape
   #:BoundingShapeStore
   #:CompositeBounding
   #:check-collision

   #:update-animations_
   #:update-animations

   #:SoundMap
   #:SoundMapStore
   #:LoadSoundErr
   #:SoundAlreadyFound
   #:load-and-store-sound
   #:load-and-store-sound#
   #:get-sound
   #:get-sound#
   #:unstore-sound
   #:unstore-all-sounds

   #:MusicMap
   #:MusicMapStore
   #:LoadMusicErr
   #:MusicAlreadyFound
   #:load-and-store-music
   #:load-and-store-music#
   #:get-music
   #:get-music#
   #:unstore-music
   #:unstore-all-music
   ))

(in-package :ecs/raylib)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;              Misc                 ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (repr :native rl::rectangle)
  (define-type RlRectangle
    "FFI rectangle type, used comprehensively by Raylib.")

  (declare rl-rect (Single-Float * Single-Float * Single-Float * Single-Float -> RlRectangle))
  (define (rl-rect x y w h)
    (lisp (-> RlRectangle) (x y w h)
      (rl:make-rectangle :x x :y y :width w :height h)))

  (declare rl-r-x (RlRectangle -> Single-Float))
  (define (rl-r-x r)
    (lisp (-> Single-Float) (r)
      (rl:rectangle-x r)))

  (declare rl-r-y (RlRectangle -> Single-Float))
  (define (rl-r-y r)
    (lisp (-> Single-Float) (r)
      (rl:rectangle-y r)))

  (declare rl-r-w (RlRectangle -> Single-Float))
  (define (rl-r-w r)
    (lisp (-> Single-Float) (r)
      (rl:rectangle-width r)))

  (declare rl-r-h (RlRectangle -> Single-Float))
  (define (rl-r-h r)
    (lisp (-> Single-Float) (r)
      (rl:rectangle-height r)))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;             Colors                ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (repr :native cl:symbol)
  (define-type Color))

;; TODO: This didn't work. Figure out a better way to make colors.
;; (declare color (String -> Color))
;; (define (color name)
;;   (lisp (-> Color) (name)
;;     (cl:make-symbol name)))

(cl:defmacro color (color-keyword)
  `(lisp (-> Color) ()
     ,color-keyword))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;            Textures               ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (repr :native rl::texture)
  (define-type Texture)

  (declare texture-width (Texture -> Integer))
  (define (texture-width texture)
    (lisp (-> Integer) (texture)
      (rl:texture-width texture)))

  (declare texture-height (Texture -> Integer))
  (define (texture-height texture)
    (lisp (-> Integer) (texture)
      (rl:texture-height texture)))

  (repr :native rl::render-texture)
  (define-type RenderTexture)

  (repr :native rl::patch-info)
  (define-type NPatchInfo)

  (repr :enum)
  (define-type NPatchLayout
    NPatchLayoutNinePatch
    NPatchLayoutThreePatchVertical
    NPatchLayoutThreePatchHorizontal)

  (repr :native cl:symbol)
  (define-type NPatchLayout%)

  (declare unwrap-npatch-layout (NPatchLayout -> NPatchLayout%))
  (define (unwrap-npatch-layout layout)
    (lisp (-> NPatchLayout%) (layout)
      (cl:ecase layout
        (NPatchLayout/NPatchLayoutNinePatch :nine-patch)
        (NPatchLayout/NPatchLayoutThreePatchVertical :three-patch-vertical)
        (NPatchLayout/NPatchLayoutThreePatchHorizontal :three-patch-horizontal))))

  (repr :native rl::image)
  (define-type Image)

  (repr :enum)
  (define-type TextureFilter
    TextureFilterPoint
    TextureFilterBilinear
    TextureFilterTrilinear
    TextureFilterAnisotropic4x
    TextureFilterAnisotropic8x
    TextureFilterAnisotropic16x)

  (repr :native cl:symbol)
  (define-type TextureFilter%)

  (declare unwrap-texture-filter (TextureFilter -> TextureFilter%))
  (define (unwrap-texture-filter tex-filter)
    (lisp (-> TextureFilter%) (tex-filter)
      (cl:ecase tex-filter
        (TextureFilter/TextureFilterPoint :point)
        (TextureFilter/TextureFilterBilinear :bilinear)
        (TextureFilter/TextureFilterTrilinear :trilinear)
        (TextureFilter/TextureFilterAnisotropic4x :anisotropic-4x)
        (TextureFilter/TextureFilterAnisotropic8x :anisotropic-8x)
        (TextureFilter/TextureFilterAnisotropic16x :anisotropic-16x))))

  (repr :enum)
  (define-type TextureWrap
    TextureWrapRepeat
    TextureWrapClamp
    TextureWrapMirrorRepeat
    TextureWrapMirrorClamp)

  (repr :native cl:symbol)
  (define-type TextureWrap%)

  (declare unwrap-texture-wrap (TextureWrap -> TextureWrap%))
  (define (unwrap-texture-wrap wrap)
    (lisp (-> TextureWrap%) (wrap)
      (cl:ecase wrap
        (TextureWrap/TextureWrapRepeat :repeat)
        (TextureWrap/TextureWrapClamp :clamp)
        (TextureWrap/TextureWrapMirrorRepeat :mirror-repeat)
        (TextureWrap/TextureWrapMirrorClamp :mirror-clamp))))

  (declare make-npatch-info (RlRectangle * Integer * Integer * Integer * Integer * NPatchLayout -> NPatchInfo))
  (define (make-npatch-info source left top right bottom layout)
    (let layout% = (unwrap-npatch-layout layout))
    (lisp (-> NPatchInfo) (source left top right bottom layout%)
      (rl:make-patch-info
       :source source
       :left left
       :top top
       :right right
       :bottom bottom
       :layout layout%)))

  (declare load-texture ((MonadIo :m) (Into :s String) => :s -> :m Texture))
  (define (load-texture filename)
    (let path = (as String filename))
    (wrap-io
      (lisp (-> Texture) (path)
        (rl:load-texture path))))

  (declare load-texture-from-image (MonadIo :m => Image -> :m Texture))
  (define (load-texture-from-image image)
    (wrap-io
      (lisp (-> Texture) (image)
        (rl:load-texture-from-image image))))

  (declare load-render-texture (MonadIo :m => UFix * UFix -> :m RenderTexture))
  (define (load-render-texture width height)
    (wrap-io
      (lisp (-> RenderTexture) (width height)
        (rl:load-render-texture width height))))

  (declare unload-texture (MonadIo :m => Texture -> :m Unit))
  (define (unload-texture texture)
    (wrap-io
      (lisp (-> :a) (texture)
        (rl:unload-texture texture))
      Unit))

  (declare unload-render-texture (MonadIo :m => RenderTexture -> :m Unit))
  (define (unload-render-texture texture)
    (wrap-io
      (lisp (-> :a) (texture)
        (rl:unload-render-texture texture))
      Unit))

  (declare update-texture (MonadIo :m => Texture * :a -> :m Unit))
  (define (update-texture texture data)
    (wrap-io
      (lisp (-> :a) (texture data)
        (rl:update-texture texture data))
      Unit))

  (declare update-texture-rec (MonadIo :m => Texture * RlRectangle * :a -> :m Unit))
  (define (update-texture-rec texture rectangle data)
    (wrap-io
      (lisp (-> :a) (texture rectangle data)
        (rl:update-texture-rec texture rectangle data))
      Unit))

  (declare gen-texture-mipmaps (MonadIo :m => Texture -> :m Unit))
  (define (gen-texture-mipmaps texture)
    (wrap-io
      (lisp (-> :a) (texture)
        (rl:gen-texture-mipmaps texture))
      Unit))

  (declare set-texture-filter (MonadIo :m => Texture * TextureFilter -> :m Unit))
  (define (set-texture-filter texture filter)
    (let filter% = (unwrap-texture-filter filter))
    (wrap-io
      (lisp (-> :a) (texture filter%)
        (rl:set-texture-filter texture filter%))
      Unit))

  (declare set-texture-wrap (MonadIo :m => Texture * TextureWrap -> :m Unit))
  (define (set-texture-wrap texture wrap)
    (let wrap% = (unwrap-texture-wrap wrap))
    (wrap-io
      (lisp (-> :a) (texture wrap%)
        (rl:set-texture-wrap texture wrap%))
      Unit))

  (declare draw-texture (MonadIo :m => Texture * Integer * Integer * Color -> :m Unit))
  (define (draw-texture texture pos-x pos-y tint)
    (wrap-io
      (lisp (-> :a) (texture pos-x pos-y tint)
        (rl:draw-texture texture pos-x pos-y tint))
      Unit))

  (declare draw-texture-v (MonadIo :m => Texture * Vector2 * Color -> :m Unit))
  (define (draw-texture-v texture position tint)
    (wrap-io
      (lisp (-> :a) (texture position tint)
        (rl:draw-texture-v texture position tint))
      Unit))

  (declare draw-texture-ex (MonadIo :m => Texture * Vector2 * Single-Float * Single-Float * Color -> :m Unit))
  (define (draw-texture-ex texture position rotation scale tint)
    (wrap-io
      (lisp (-> :a) (texture position rotation scale tint)
        (rl:draw-texture-ex texture position rotation scale tint))
      Unit))

  (declare draw-texture-rec (MonadIo :m => Texture * RlRectangle * Vector2 * Color -> :m Unit))
  (define (draw-texture-rec texture source position tint)
    (wrap-io
      (lisp (-> :a) (texture source position tint)
        (rl:draw-texture-rec texture source position tint))
      Unit))

  (declare draw-texture-pro (MonadIo :m
                             => Texture * RlRectangle * RlRectangle * Vector2 * Single-Float * Color -> :m Unit))
  (define (draw-texture-pro texture source dest origin rotation tint)
    (wrap-io
      (lisp (-> :a) (texture source dest origin rotation tint)
        (rl:draw-texture-pro texture source dest origin rotation tint))
      Unit))

  (declare draw-texture-n-patch (MonadIo :m
                                 => Texture * NPatchInfo * RlRectangle * Vector2 * Single-Float * Color -> :m Unit))
  (define (draw-texture-n-patch texture npatch-info dest origin rotation tint)
    (wrap-io
      (lisp (-> :a) (texture npatch-info dest origin rotation tint)
        (rl:draw-texture-n-patch texture npatch-info dest origin rotation tint))
      Unit))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;             Windows               ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (define-struct WindowConfig
    (width UFix)
    (height UFix)
    (title String)
    (fps UFix))

  (declare window-should-close (MonadIo :m => :m Boolean))
  (define window-should-close
    (wrap-io
      (lisp (-> Boolean) ()
        (rl:window-should-close))))

  (declare window-should-not-close (MonadIo :m => :m Boolean))
  (define window-should-not-close
    (wrap-io
      (lisp (-> Boolean) ()
        (cl:not (rl:window-should-close)))))

  (declare with-window (UnliftIO :m IO => WindowConfig * :m :a -> :m Unit))
  (define (with-window (WindowConfig w h title fps) m-op)
    (with-run-in-io
      (fn (run)
        (let f = (fn ()
                   (run-io!
                    (run m-op))))
        (wrap-io
          (lisp (-> :a) (w h title fps f)
            (rl:with-window (w h title)
              (rl:set-target-fps fps)
              (call-coalton-function f)))
          Unit)))))

(cl:defmacro do-with-window (window-config cl:&body body)
  `(with-window ,window-config
     (do
      ,@body)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;              Cursor               ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare show-cursor (MonadIo :m => :m Unit))
  (define show-cursor
    "Show the cursor."
    (wrap-io
      (lisp (-> :a) ()
        (rl:show-cursor))
      Unit))

  (declare hide-cursor (MonadIo :m => :m Unit))
  (define hide-cursor
    "Hide the cursor."
    (wrap-io
      (lisp (-> :a) ()
        (rl:hide-cursor))
      Unit))

  (declare cursor-hidden? (MonadIo :m => :m Boolean))
  (define cursor-hidden?
    "Check if the cursor is hidden."
    (wrap-io
      (lisp (-> Boolean) ()
        (rl:is-cursor-hidden))))

  (declare cursor-on-screen? (MonadIo :m => :m Boolean))
  (define cursor-on-screen?
    "Check if the cursor is on the screen."
    (wrap-io
      (lisp (-> Boolean) ()
        (rl:is-cursor-on-screen))))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;              Input                ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (repr :enum)
  (define-type Key
    KeyRight
    KeyLeft
    KeyUp
    KeyDown
    KeyEnter
    KeySpace)

  (repr :native cl:symbol)
  (define-type Key%)

  (declare unwrap-key (Key -> Key%))
  (define (unwrap-key key)
    (lisp (-> Key%) (key)
      (cl:ecase key
        (Key/KeyRight :key-right)
        (Key/KeyLeft :key-left)
        (Key/KeyUp :key-up)
        (Key/KeyDown :key-down)
        (Key/KeyEnter :key-enter)
        (Key/KeySpace :key-space)
        )))

  (declare is-key-pressed (MonadIo :m => Key -> :m Boolean))
  (define (is-key-pressed key)
    "Check if a key has been pressed once."
    (wrap-io
      (let key_ = (unwrap-key key))
      (lisp (-> Boolean) (key_)
        (rl:is-key-pressed key_))))

  (declare is-key-down (MonadIo :m => Key -> :m Boolean))
  (define (is-key-down key)
    "Check if a key is being pressed."
    (wrap-io
      (let key_ = (unwrap-key key))
      (lisp (-> Boolean) (key_)
        (rl:is-key-down key_))))

  (declare is-key-released (MonadIo :m => Key -> :m Boolean))
  (define (is-key-released key)
    "Check if a key has been released once."
    (wrap-io
      (let key_ = (unwrap-key key))
      (lisp (-> Boolean) (key_)
        (rl:is-key-released key_))))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;     Drawing-related Functions     ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  ;; ;; TODO: Could make drawing typesafe by having a unique drawing monad
  (declare with-drawing (UnliftIO :m IO => :m :a -> :m Unit))
  (define (with-drawing m-op)
    (with-run-in-io
      (fn (run)
        (let  f = (fn ()
                    (run-io! (run m-op))))
        (wrap-io
          (lisp (-> :a) (f)
            (rl:with-drawing
              (call-coalton-function f)))
          Unit))))

  (declare clear-background (MonadIo :m => Color -> :m Unit))
  (define (clear-background color)
    (wrap-io
      (lisp (-> :a) (color)
        (rl:clear-background color))
      Unit))
  )

(cl:defmacro do-with-drawing (cl:&body body)
  `(with-drawing
     (do
      ,@body)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;      Text-related Functions       ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare draw-fps (MonadIo :m => Integer * Integer -> :m Unit))
  (define (draw-fps x y)
    (wrap-io
      (lisp (-> :a) (x y)
        (rl:draw-fps x y))
      Unit))

  (declare draw-text ((MonadIo :m) (Into :s String) => :s * Integer * Integer * Integer * Color -> :m Unit))
  (define (draw-text msg x y font-size color)
    (let str = (as String msg))
    (wrap-io
      (lisp (-> :a) (str x y font-size color)
        (rl:draw-text str x y font-size color))
      Unit))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;      Shape-related Functions      ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare draw-circle (MonadIo :m => Integer * Integer * Single-Float * Color -> :m Unit))
  (define (draw-circle x y r color)
    (wrap-io
      (lisp (-> :a) (x y r color)
        (rl:draw-circle x y r color))
      Unit))

  (declare draw-circle-v (MonadIo :m => Vector2 * Single-Float * Color -> :m Unit))
  (define (draw-circle-v pos r color)
    (wrap-io
      (lisp (-> :a) (pos r color)
        (rl:draw-circle-v pos r color))
      Unit))

  (declare draw-circle-lines (MonadIo :m => Integer * Integer * Single-Float * Color -> :m Unit))
  (define (draw-circle-lines x y r color)
    (wrap-io
      (lisp (-> :a) (x y r color)
        (rl:draw-circle-lines x y r color))
      Unit))

  (declare draw-circle-lines-v (MonadIo :m => Vector2 * Single-Float * Color -> :m Unit))
  (define (draw-circle-lines-v pos r color)
    (wrap-io
      (lisp (-> :a) (pos r color)
        (rl:draw-circle-lines-v pos r color))
      Unit))

  (declare draw-triangle (MonadIo :m => Vector2 * Vector2 * Vector2 * Color -> :m Unit))
  (define (draw-triangle v1 v2 v3 color)
    (wrap-io
      (lisp (-> :a) (v1 v2 v3 color)
        (rl:draw-triangle v1 v2 v3 color))
      Unit))

  (declare draw-triangle-lines (MonadIo :m => Vector2 * Vector2 * Vector2 * Color -> :m Unit))
  (define (draw-triangle-lines v1 v2 v3 color)
    (wrap-io
      (lisp (-> :a) (v1 v2 v3 color)
        (rl:draw-triangle-lines v1 v2 v3 color))
      Unit))

  (declare draw-triangle-v (MonadIo :m  => Vector2 * Vector2 * Vector2 * Vector2 * Color -> :m Unit))
  (define (draw-triangle-v pos v1 v2 v3 color)
    (wrap-io
      (let v1_ = (v+ pos v1))
      (let v2_ = (v+ pos v2))
      (let v3_ = (v+ pos v3))
      (lisp (-> :a) (v1_ v2_ v3_ color)
        (rl:draw-triangle v1_ v2_ v3_ color))
      Unit))

  (declare draw-triangle-lines-v (MonadIo :m  => Vector2 * Vector2 * Vector2 * Vector2 * Color -> :m Unit))
  (define (draw-triangle-lines-v pos v1 v2 v3 color)
    (wrap-io
      (let v1_ = (v+ pos v1))
      (let v2_ = (v+ pos v2))
      (let v3_ = (v+ pos v3))
      (lisp (-> :a) (v1_ v2_ v3_ color)
        (rl:draw-triangle-lines v1_ v2_ v3_ color))
      Unit))

  (declare draw-rectangle (MonadIo :m
                           => Single-Float * Single-Float * Single-Float * Single-Float * Color -> :m Unit))
  (define (draw-rectangle x y width height color)
    (wrap-io
      (lisp (-> :a) (x y width height color)
        (rl:draw-rectangle x y width height color))
      Unit))

  (declare draw-rectangle-lines (MonadIo :m
                                 => Integer * Integer * Integer * Integer * Color -> :m Unit))
  (define (draw-rectangle-lines x y width height color)
    (wrap-io
      (lisp (-> :a) (x y width height color)
        (rl:draw-rectangle-lines x y width height color))
      Unit))

  (declare draw-rectangle-v (MonadIo :m => Vector2 * Vector2 * Color -> :m Unit))
  (define (draw-rectangle-v pos size color)
    (wrap-io
      (lisp (-> :a) (pos size color)
        (rl:draw-rectangle-v pos size color))
      Unit))

  (declare draw-rectangle-lines-v (MonadIo :m => Vector2 * Vector2 * Color -> :m Unit))
  (define (draw-rectangle-lines-v pos size color)
    (draw-rectangle-lines (round (vx pos))
                          (round (vy pos))
                          (round (vx size))
                          (round (vy size))
                          color))

  (declare draw-rectangle-rec (MonadIo :m => RlRectangle * Color -> :m Unit))
  (define (draw-rectangle-rec rec color)
    "Draw a color filled rectangle."
    (wrap-io
      (lisp (-> :a) (rec color)
        (rl:draw-rectangle-rec rec color))
      Unit))

  (declare draw-rectangle-lines-rec (MonadIo :m => RlRectangle * Single-Float * Color -> :m Unit))
  (define (draw-rectangle-lines-rec rec line-thickness color)
    (wrap-io
      (lisp (-> :a) (rec line-thickness color)
        (rl:draw-rectangle-lines-ex rec line-thickness color))
      Unit))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;            Camera2D               ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (repr :native rl::camera2d)
  (define-type Camera2D)

  (declare make-camera2d (Void -> Camera2D))
  (define (make-camera2d)
    "Make a Camera2D starting at (0,0)."
    (let offset = (vec2 0.0 0.0))
    (let target = (vec2 0.0 0.0))
    (let rotation = 0.0)
    (let zoom = 1.0)
    (lisp (-> Camera2D) (offset target rotation zoom)
      (rl:make-camera2d
       :offset offset
       :target target
       :rotation rotation
       :zoom zoom)))

  (declare camera2d-offset_ (Camera2D -> Vector2))
  (define (camera2d-offset_ camera)
    (lisp (-> Vector2) (camera)
      (rl:camera2d-offset camera)))

  (declare camera2d-target_ (Camera2D -> Vector2))
  (define (camera2d-target_ camera)
    (lisp (-> Vector2) (camera)
      (rl:camera2d-target camera)))

  (declare camera2d-rotation_ (Camera2D -> Single-Float))
  (define (camera2d-rotation_ camera)
    (lisp (-> Single-Float) (camera)
      (rl:camera2d-rotation camera)))

  (declare camera2d-zoom_ (Camera2D -> Single-Float))
  (define (camera2d-zoom_ camera)
    (lisp (-> Single-Float) (camera)
      (rl:camera2d-zoom camera)))

  (declare set-camera2d-offset_ (MonadIO :m => Vector2 * Camera2D -> :m Unit))
  (define (set-camera2d-offset_ offset camera)
    (wrap-io
      (lisp (-> :a) (offset camera)
        (cl:setf (rl:camera2d-offset camera) offset))
      Unit))

  (declare set-camera2d-target_ (MonadIO :m => Vector2 * Camera2D -> :m Unit))
  (define (set-camera2d-target_ target camera)
    (wrap-io
      (lisp (-> :a) (target camera)
        (cl:setf (rl:camera2d-target camera) target))
      Unit))

  (declare set-camera2d-rotation_ (MonadIO :m => Single-Float * Camera2D -> :m Unit))
  (define (set-camera2d-rotation_ rotation camera)
    (wrap-io
      (lisp (-> :a) (rotation camera)
        (cl:setf (rl:camera2d-rotation camera) rotation))
      Unit))

  (declare set-camera2d-zoom_ (MonadIO :m => Single-Float * Camera2D -> :m Unit))
  (define (set-camera2d-zoom_ zoom camera)
    (wrap-io
      (lisp (-> :a) (zoom camera)
        (cl:setf (rl:camera2d-zoom camera) zoom))
      Unit))

  (declare with-camera2d_ (UnliftIO :m IO => Camera2D * :m :a -> :m Unit))
  (define (with-camera2d_ camera m-op)
    "Run M-OP with CAMERA."
    (with-run-in-io
      (fn (run)
        (let f = (fn ()
                   (run m-op)))
        (wrap-io
          (lisp (-> :a) (camera f)
            (rl:with-mode-2d (camera)
              (call-coalton-function f)))
          Unit))))
  )

(cl:defmacro do-with-camera2d_ (camera cl:&body body)
  `(with-camera2d_ ,camera
     (do
      ,@body)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;           Collisions              ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare check-collision-circles (Vector2 * Single-Float * Vector2 * Single-Float -> Boolean))
  (define (check-collision-circles pos1 r1 pos2 r2)
    (lisp (-> Boolean) (pos1 r1 pos2 r2)
      (rl:check-collision-circles pos1 r1 pos2 r2)))

  (declare check-collision-circle-line (Vector2 * Single-Float * Vector2 * Vector2 -> Boolean))
  (define (check-collision-circle-line pos1 r1 start2 end2)
    (lisp (-> Boolean) (pos1 r1 start2 end2)
      (rl:check-collision-circle-line pos1 r1 start2 end2)))

  (declare check-collision-lines (Vector2 * Vector2 * Vector2 * Vector2 -> Boolean))
  (define (check-collision-lines p11 p12 p21 p22)
    "Check if the line from P11 to P22 intersects with the line from P21 to P22."
    (lisp (-> Boolean) (p11 p12 p21 p22)
      (rl:check-collision-lines p11 p12 p21 p22 (cffi:null-pointer))))

  (declare check-collision-rects (RlRectangle * RlRectangle -> Boolean))
  (define (check-collision-rects rec1 rec2)
    (lisp (-> Boolean) (rec1 rec2)
      (rl:check-collision-recs rec1 rec2)))

  (declare check-collision-circle-rec (Vector2 * Single-Float * RlRectangle -> Boolean))
  (define (check-collision-circle-rec pos1 r1 rec2)
    (lisp (-> Boolean) (pos1 r1 rec2)
      (rl:check-collision-circle-rec pos1 r1 rec2)))

  (declare get-collision-rec (RlRectangle * RlRectangle -> Optional RlRectangle))
  (define (get-collision-rec rec1 rec2)
    (let result =
      (lisp (-> RlRectangle) (rec1 rec2)
        (rl:get-collision-rec rec1 rec2)))
    (if (and (== 0.0 (rl-r-w result))
             (== 0.0 (rl-r-h result)))
        None
        (Some result)))

  (declare get-collision-pt (Vector2 * Vector2 * Vector2 * Vector2 -> Optional Vector2))
  (define (get-collision-pt p11 p12 p21 p22)
    "Get the point (if any) where the line from P11 to P12 intersects the line
from P21 to P22."
    (lisp (-> (Optional Vector2)) (p11 p12 p21 p22)
      (cffi:with-foreign-object (collision '(:struct rl::%vector2))
        (cl:let ((hit? (rl:check-collision-lines p11 p12 p21 p22 collision)))
          (cl:if hit?
                 (call-coalton-function
                  Some
                  (cl:let ((x (cffi:mem-aref collision :float 0))
                           (y (cffi:mem-aref collision :float 1)))
                    (v:vec x y)))
                 None)))))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;             Frames                ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

 (declare get-frame-time (MonadIo :m => :m Single-Float))
 (define get-frame-time
   "Get time in seconds for last frame drawn."
   (wrap-io
    (lisp (-> Single-Float) ()
      (rl:get-frame-time))))

  (declare get-time (MonadIo :m => :m Double-Float))
  (define get-time
    "Get elapsed time in seconds since init-window."
    (wrap-io
     (lisp (-> Double-Float) ()
       (rl:get-time))))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;         Audio - General           ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare init-audio-device (MonadIo :m => :m Unit))
  (define init-audio-device
    (wrap-io
      (lisp (-> :a) ()
        (rl:init-audio-device))
      Unit))

  (declare close-audio-device (MonadIo :m => :m Unit))
  (define close-audio-device
    (wrap-io
      (lisp (-> :a) ()
        (rl:close-audio-device))
      Unit))

  (declare audio-device-ready? (MonadIo :m => :m Boolean))
  (define audio-device-ready?
    (wrap-io
      (lisp (-> Boolean) ()
        (rl:is-audio-device-ready))))

  (declare set-master-volume (MonadIo :m => Single-Float -> :m Unit))
  (define (set-master-volume volume)
    (wrap-io
      (lisp (-> :a) (volume)
        (rl:set-master-volume volume))
      Unit))

  (declare get-master-volume (MonadIo :m => :m Single-Float))
  (define get-master-volume
    (wrap-io
      (lisp (-> Single-Float) ()
        (rl:get-master-volume))))

  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;          Audio - Sound            ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (repr :native cl:t) ;cl:cons)
  (define-type Sound)

  (declare load-sound ((MonadIo :m) (Into :s String) => :s -> :m Sound))
  (define (load-sound filename)
    "Load a sound from file."
    (wrap-io
      (let filename-str = (as String filename))
      (lisp (-> Sound) (filename-str)
        (rl:load-sound filename-str))))

  (declare unload-sound (MonadIo :m => Sound -> :m Unit))
  (define (unload-sound sound)
    (wrap-io
      (lisp (-> :a) (sound)
        (rl:unload-sound sound))
      Unit))

  (declare play-sound (MonadIo :m => Sound -> :m Unit))
  (define (play-sound sound)
    (wrap-io
      (lisp (-> :a) (sound)
        (rl:play-sound sound))
      Unit))

  (declare pause-sound (MonadIo :m => Sound -> :m Unit))
  (define (pause-sound sound)
    (wrap-io
      (lisp (-> :a) (sound)
        (rl:pause-sound sound))
      Unit))

  (declare stop-sound (MonadIo :m => Sound -> :m Unit))
  (define (stop-sound sound)
    (wrap-io
      (lisp (-> :a) (sound)
        (rl:stop-sound sound))
      Unit))

  (declare resume-sound (MonadIo :m => Sound -> :m Unit))
  (define (resume-sound sound)
    (wrap-io
      (lisp (-> :a) (sound)
        (rl:resume-sound sound))
      Unit))

  (declare set-sound-volume (MonadIo :m => Sound * Single-Float -> :m Unit))
  (define (set-sound-volume sound volume)
    (wrap-io
      (lisp (-> :a) (sound volume)
        (rl:set-sound-volume sound volume))
      Unit))

  (declare set-sound-pitch (MonadIo :m => Sound * Single-Float -> :m Unit))
  (define (set-sound-pitch sound pitch)
    (wrap-io
      (lisp (-> :a) (sound pitch)
        (rl:set-sound-pitch sound pitch))
      Unit))

  (declare set-sound-pan (MonadIo :m => Sound * Single-Float -> :m Unit))
  (define (set-sound-pan sound pan)
    (wrap-io
      (lisp (-> :a) (sound pan)
        (rl:set-sound-pan sound pan))
      Unit))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;          Audio - Music            ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (repr :native cl:t) ;cl:cons)
  (define-type Music)

  (declare load-music-stream ((MonadIo :m) (Into :s String) => :s -> :m Music))
  (define (load-music-stream filename)
    "Load a music stream from a file."
    (wrap-io
      (let filename-str = (as String filename))
      (lisp (-> Music) (filename-str)
        (rl:load-music-stream filename-str))))

  (declare update-music-stream (MonadIo :m => Music -> :m Unit))
  (define (update-music-stream music)
    "Updates buffers for music streaming. Must run every frame!"
    (wrap-io
      (lisp (-> :a) (music)
        (rl:update-music-stream music))
      Unit))

  ;; TODO: Figure this out. Maybe need to patch in the more recent is-music-valid?
  ;; It's throwing a pointer error.
  ;; (declare is-music-valid? (Music -> Boolean))
  ;; (define (is-music-valid? music)
  ;;   "Check if a music stream is valid (context and buffers initialized)."
  ;;   (lisp (-> Boolean) (music)
  ;;     (rl:is-music-ready music)))

  (declare unload-music-stream (MonadIo :m => Music -> :m Unit))
  (define (unload-music-stream music)
    (wrap-io
      (lisp (-> :a) (music)
        (rl:unload-music-stream music))
      Unit))

  (declare play-music-stream (MonadIo :m => Music -> :m Unit))
  (define (play-music-stream music)
    (wrap-io
      (lisp (-> :a) (music)
        (rl:play-music-stream music))
      Unit))

  (declare stop-music-stream (MonadIo :m => Music -> :m Unit))
  (define (stop-music-stream music)
    (wrap-io
      (lisp (-> :a) (music)
        (rl:stop-music-stream music))
      Unit))

  (declare pause-music-stream (MonadIo :m => Music -> :m Unit))
  (define (pause-music-stream music)
    (wrap-io
      (lisp (-> :a) (music)
        (rl:pause-music-stream music))
      Unit))

  (declare resume-music-stream (MonadIo :m => Music -> :m Unit))
  (define (resume-music-stream music)
    (wrap-io
      (lisp (-> :a) (music)
        (rl:resume-music-stream music))
      Unit))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;     ECS Integration - Camera      ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  ;; NOTE: Storing a mutable type in a component like this is DANGEROUS.
  ;; Don't do this at home.
  (define-instance (Component (Unique Camera2D) Camera2D))
  (define-type-alias CameraStore (Unique Camera2D))

  (declare initialize-camera (HasSet :w :m CameraStore Camera2D
                              => SystemT :w :m Unit))
  (define initialize-camera
    "Initialize the Camera2D component with a new camera centered at (0,0)."
    (set global-ent (make-camera2d)))

  (declare camera2d-offset (HasGet :w :m CameraStore Camera2D
                            => SystemT :w :m Vector2))
  (define camera2d-offset
    "Get the offset vector for the camera."
    (do
     (c <- (get global-ent))
     (pure (camera2d-offset_ c))))

  (declare camera2d-target (HasGet :w :m CameraStore Camera2D
                            => SystemT :w :m Vector2))
  (define camera2d-target
    "Get the target vector for the camera."
    (do
     (c <- (get global-ent))
     (pure (camera2d-target_ c))))

  (declare camera2d-rotation (HasGet :w :m CameraStore Camera2D
                              => SystemT :w :m Single-Float))
  (define camera2d-rotation
    "Get the rotation of the camera."
    (do
     (c <- (get global-ent))
     (pure (camera2d-rotation_ c))))

  (declare camera2d-zoom (HasGet :w :m CameraStore Camera2D
                          => SystemT :w :m Single-Float))
  (define camera2d-zoom
    "Get the zoom factor of the camera."
    (do
     (c <- (get global-ent))
     (pure (camera2d-zoom_ c))))

  (declare set-camera2d-offset ((MonadIO :m)
                                (HasGet :w :m CameraStore Camera2D)
                                => Vector2 -> SystemT :w :m Unit))
  (define (set-camera2d-offset offset)
    "Set the offset vector for the camera."
    (do
     (c <- (get global-ent))
     (set-camera2d-offset_ offset c)))

  (declare set-camera2d-target ((MonadIO :m)
                                (HasGet :w :m CameraStore Camera2D)
                                => Vector2 -> SystemT :w :m Unit))
  (define (set-camera2d-target target)
    "Set the target vector for the camera."
    (do
     (c <- (get global-ent))
     (set-camera2d-target_ target c)))

  (declare set-camera2d-rotation ((MonadIO :m)
                                  (HasGet :w :m CameraStore Camera2D)
                                  => Single-Float -> SystemT :w :m Unit))
  (define (set-camera2d-rotation rotation)
    "Set the rotation of the camera."
    (do
     (c <- (get global-ent))
     (set-camera2d-rotation_ rotation c)))

  (declare set-camera2d-zoom ((MonadIO :m)
                              (HasGet :w :m CameraStore Camera2D)
                              => Single-Float -> SystemT :w :m Unit))
  (define (set-camera2d-zoom zoom)
    "Set the zoom factor of the camera."
    (do
     (c <- (get global-ent))
     (set-camera2d-zoom_ zoom c)))

  (declare with-camera2d ((UnliftIO :m IO)
                          (HasGet :w :m CameraStore Camera2D)
                          => SystemT :w :m :a -> SystemT :w :m Unit))
  (define (with-camera2d m-op)
    "Run M-OP with the Camera2D stored in the (Unique Camera2D) component."
    (do
     (camera <- (get global-ent))
     (with-camera2d_ camera m-op)))
)

(cl:defmacro do-with-camera2d (cl:&body body)
  `(with-camera2d
     (do
      ,@body)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;     ECS Integration - Textures    ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (define-type-alias TextureMap (hm:HashMap String Texture))
  (define-type-alias TextureMapStore (Global TextureMap))
  (define-instance (Component TextureMapStore TextureMap))

  (define-type LoadTextureErr
    (TextureAlreadyFound String))

  (define-instance (Into LoadTextureErr String)
    (define (into err)
      (match err
        ((TextureAlreadyFound key)
         (build-str "Already loaded texture keyed " key)))))

  (define-instance (Signalable LoadTextureErr)
    (define (error err)
      (error
       (as String err))))

  (declare load-and-store-texture ((MonadIo :m)
                                   (Into :s String)
                                   (Into :k String)
                                   (HasGetSet :w :m TextureMapStore TextureMap)
                                   => :s * :k -> SystemT :w :m (Result LoadTextureErr Texture)))
  (define (load-and-store-texture filename key)
    "Load texture at FILENAME and store it under KEY."
    (do
     (tex-map <- (get global-ent))
     (let key-str = (as String key))
     (do-if (opt:some? (hm:lookup tex-map key-str))
         (pure (Err (TextureAlreadyFound key-str)))
       (texture <- (load-texture filename))
       (set global-ent (hm:insert tex-map key-str texture))
       (pure (Ok texture)))))

  (declare load-and-store-texture# ((MonadIo :m)
                                    (Into :s String)
                                    (Into :k String)
                                    (HasGetSet :w :m TextureMapStore TextureMap)
                                    => :s * :k -> SystemT :w :m Texture))
  (define (load-and-store-texture# filename key)
    "Load texture at FILENAME and store it under KEY. If a texture already exists,
raise an error."
    (map r:ok-or-error (load-and-store-texture filename key)))

  (declare get-texture ((MonadIo :m)
                        (Into :k String)
                        (HasGet :w :m TextureMapStore TextureMap)
                        => :k -> SystemT :w :m (Optional Texture)))
  (define (get-texture key)
    "Get the loaded-texture stored under KEY."
    (do
     (tex-map <- (get global-ent))
     (pure (hm:lookup tex-map (as String key)))))

  (declare get-texture# ((MonadIo :m)
                         (Into :k String)
                         (HasGet :w :m TextureMapStore TextureMap)
                         => :k -> SystemT :w :m Texture))
  (define (get-texture# key)
    "Get the loaded-texture stored under KEY. Errors if not found."
    (map (fn (x) (opt:from-some "Could not find texture." x))
         (get-texture key)))

  (declare unstore-texture ((MonadIo :m)
                            (Into :k String)
                            (HasGetSet :w :m TextureMapStore TextureMap)
                            => :k -> SystemT :w :m Unit))
  (define (unstore-texture key)
    "Unload texture under KEY and remove it from the texture map."
    (do
     (tex-map <- (get global-ent))
     (let str-key = (as String key))
     (do-when-val (texture (hm:lookup tex-map str-key))
       (unload-texture texture)
       (set global-ent (hm:remove tex-map str-key)))))

  (declare unstore-all-textures ((MonadIo :m)
                                 (HasGetSet :w :m TextureMapStore TextureMap)
                                 => SystemT :w :m Unit))
  (define unstore-all-textures
    "Unload all textures and unload them."
    (do
     (tex-map <- (get global-ent))
     (let _ = (the TextureMap tex-map))
     (do-foreach (texture (hm:values-iter tex-map))
       (unload-texture texture))
     (set global-ent (the TextureMap hm:empty))))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;     ECS Integration - Drawing     ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  (define-type Shape
   ;; Circle r
   (Circle Single-Float)
   ;; Triangle p1 p2 p3
   (Triangle Vector2 Vector2 Vector2)
   ;; Rectangle width height
   (Rectangle Single-Float Single-Float))

  (declare translate-triangle (Vector2 * Vector2 * Vector2 * Vector2 -> Tuple3 Vector2 Vector2 Vector2))
  (define (translate-triangle pos v1 v2 v3)
    (Tuple3 (v+ pos v1) (v+ pos v2) (v+ pos v3)))

  (declare check-circle-triangle (Vector2 * Single-Float * Vector2 * Vector2 * Vector2 -> Boolean))
  (define (check-circle-triangle pos1 r1 v1 v2 v3)
    (or (check-collision-circle-line pos1 r1 v1 v2)
        (check-collision-circle-line pos1 r1 v2 v3)
        (check-collision-circle-line pos1 r1 v1 v3)))

  (declare check-rect-line (Vector2 * Single-Float * Single-Float * Vector2 * Vector2 -> Boolean))
  (define (check-rect-line pos1 w1 h1 v21 v22)
    "Check if a rectangle at pos1 with w1 and h1 intersects line from v21 to v22."
    (let x11 = (vx pos1))
    (let x12 = (+ x11 w1))
    (let y11 = (vy pos1))
    (let y12 = (+ y11 h1))
    (let top-l = pos1)
    (let bot-l = (vec2 x11 y12))
    (let top-r = (vec2 x12 y11))
    (let bot-r = (vec2 x12 y12))
    (or (check-collision-lines top-l bot-l v21 v22)
        (check-collision-lines top-l top-r v21 v22)
        (check-collision-lines bot-r bot-l v21 v22)
        (check-collision-lines bot-r top-r v21 v22)))

  (declare check-rec-triangle
           (Vector2 * Single-Float * Single-Float * Vector2 * Vector2 * Vector2 -> Boolean))
  (define (check-rec-triangle pos1 w1 h1 v1 v2 v3)
    "Check if a rectangle at pos1 with w1 and h1 intersects triangle with vertices v1, v2, v3."
    (let x11 = (vx pos1))
    (let x12 = (+ x11 w1))
    (let y11 = (vy pos1))
    (let y12 = (+ y11 h1))
    (let top-l = pos1)
    (let bot-l = (vec2 x11 y12))
    (let top-r = (vec2 x12 y11))
    (let bot-r = (vec2 x12 y12))
    (or
      (check-collision-lines top-l bot-l v1 v2)
      (check-collision-lines top-l top-r v1 v2)
      (check-collision-lines bot-r bot-l v1 v2)
      (check-collision-lines bot-r top-r v1 v2)

      (check-collision-lines top-l bot-l v2 v3)
      (check-collision-lines top-l top-r v2 v3)
      (check-collision-lines bot-r bot-l v2 v3)
      (check-collision-lines bot-r top-r v2 v3)

      (check-collision-lines top-l bot-l v1 v3)
      (check-collision-lines top-l top-r v1 v3)
      (check-collision-lines bot-r bot-l v1 v3)
      (check-collision-lines bot-r top-r v1 v3)))

  (declare shapes-collide? (Vector2 * Shape * Vector2 * Shape -> Boolean))
  (define (shapes-collide? pos1 s1 pos2 s2)
    (match (Tuple s1 s2)
      ((Tuple (Circle r1) (Circle r2))
       (check-collision-circles pos1 r1 pos2 r2))
      ((Tuple (Circle r1) (Triangle v1 v2 v3))
       (let (Tuple3 v1 v2 v3) = (translate-triangle pos2 v1 v2 v3))
       (check-circle-triangle pos1 r1 v1 v2 v3))
      ((Tuple (Triangle v1 v2 v3) (Circle r2))
       (let (Tuple3 v1 v2 v3) = (translate-triangle pos1 v1 v2 v3))
       (check-circle-triangle pos2 r2 v1 v2 v3))
      ((Tuple (Triangle v11 v12 v13) (Triangle v21 v22 v23))
       (let (Tuple3 v11 v12 v13) = (translate-triangle pos1 v11 v12 v13))
       (let (Tuple3 v21 v22 v23) = (translate-triangle pos2 v21 v22 v23))
       (or (check-collision-lines v11 v12 v21 v22)
           (check-collision-lines v11 v13 v21 v22)
           (check-collision-lines v12 v13 v21 v22)
           (check-collision-lines v11 v13 v22 v23)
           (check-collision-lines v12 v13 v22 v23)
           (check-collision-lines v11 v13 v22 v23)
           (check-collision-lines v11 v12 v21 v23)
           (check-collision-lines v11 v13 v21 v23)
           (check-collision-lines v12 v13 v21 v23)))
      ((Tuple (Circle r1) (Rectangle w2 h2))
       (check-collision-circle-rec pos1 r1 (rl-rect (vx pos2) (vy pos2) w2 h2)))
      ((Tuple (Rectangle w1 h1) (Circle r2))
       (check-collision-circle-rec pos2 r2 (rl-rect (vx pos1) (vy pos1) w1 h1)))
      ((Tuple (Triangle v11 v12 v13) (Rectangle w2 h2))
       (check-rec-triangle pos2 w2 h2 v11 v12 v13))
      ((Tuple (Rectangle w1 h1) (Triangle v21 v22 v23))
       (check-rec-triangle pos1 w1 h1 v21 v22 v23))
      ((Tuple (Rectangle w1 h1) (Rectangle w2 h2))
       (check-collision-rects
        (rl-rect (vx pos1) (vy pos1) w1 h1)
        (rl-rect (vx pos2) (vy pos2) w2 h2)))))
  )

(coalton-toplevel

  (derive Eq)
  (repr :enum)
  (define-type DrawMode
    Fill
    Outline)

  (define-type DrawShape
    (DrawShape Shape Color DrawMode)
    (DrawTexture Texture)
    (CompositeShape (List DrawShape))
    )

  (define-type-alias DrawShapeStore (MapStore DrawShape))
  (define-instance (Component DrawShapeStore DrawShape))

  (declare draw-shape (MonadIo :m => Vector2 * Optional Single-Float * DrawShape -> :m Unit))
  (define (draw-shape pos ang? ds)
    (match ds
      ((DrawShape s color mode)
       (match s
         ((Circle r)
          (if (== mode Fill)
              (draw-circle-v pos r color)
              (draw-circle-lines-v pos r color)))
         ((Triangle v1 v2 v3)
          (let ang =
            (match ang?
              ((Some a) a)
              ((None) 0.0)))
          (let v1_ = (v-rot ang v1))
          (let v2_ = (v-rot ang v2))
          (let v3_ = (v-rot ang v3))
          (if (== mode Fill)
              (draw-triangle-v pos v1_ v2_ v3_ color)
              (draw-triangle-lines-v pos v1_ v2_ v3_ color)))
         ((Rectangle w h)
          (let size = (vec2 w h))
          (if (== mode Fill)
              (draw-rectangle-v pos size color)
              (draw-rectangle-lines-v pos size color)))))
      ((DrawTexture texture)
       (draw-texture-v texture pos (color :white)))
      ((CompositeShape shapes)
       (do-foreach (shape shapes)
         (draw-shape pos ang? shape)))
      ))

  (declare draw-all-shapes ((MonadIo :m)
                            (HasGetMembers :w :m DrawShapeStore DrawShape)
                            (HasGet :w :m (MapStore Position) Position)
                            (HasGet :w :m (MapStore Angle) Angle)
                            => SystemT :w :m Unit))
  (define draw-all-shapes
    "Draw all entities that have a DrawShape and a Position. Shapes will
be rotated by the Angle component, if the entity has one."
    (do-cforeach (Tuple3 s (Position p) ang?)
      (draw-shape p (map get-angle ang?) s)))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;    ECS Integration - Collisions   ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  (define-type BoundingShape
    (BoundingShape Shape)
    (CompositeBounding (List BoundingShape)))

  (define-type-alias BoundingShapeStore (MapStore BoundingShape))
  (define-instance (Component BoundingShapeStore BoundingShape))

  (declare check-collision (Vector2 * BoundingShape * Vector2 * BoundingShape -> Boolean))
  (define (check-collision pos1 bs1 pos2 bs2)
    (match (Tuple bs1 bs2)
      ((Tuple (CompositeBounding bs1s) _)
       (l:any (fn (s1)
                (check-collision pos1 s1 pos2 bs2))
              bs1s))
      ((Tuple _ (CompositeBounding bs2s))
       (l:any (fn (bs2)
                (check-collision pos1 bs1 pos2 bs2))
              bs2s))
      ((Tuple (BoundingShape s1) (BoundingShape s2))
       (shapes-collide? pos1 s1 pos2 s2))))
  )

;; (coalton-toplevel
;;   ;; TODO: For some reason the type declaration breaks this,
;;   ;; but it does seem to be inferring the correct type.
;;   ;; (declare update-animations_ ((MonadIo :m)
;;   ;;                              (Animated :a :t)
;;   ;;                              (Animation :a :c)
;;   ;;                              (HasGetSetMembers :w :m :s (AnimationComponent :a :t :c))
;;   ;;                              => t:Proxy :c -> SystemT :w :m Unit))
;;   (define (update-animations_ anim-prox)
;;     (do
;;      (delta-time <- get-frame-time)
;;      (let anim-cmp-prox = (animation-component-prox anim-prox))
;;      (let f-prx = (proxy-from-ret_ anim-cmp-prox))
;;      (let f = (t:as-proxy-of (fn (anim-cmp)
;;                                (update-animation (to-double delta-time) anim-cmp))
;;                              f-prx))
;;      (cmap f)))
;;   )

;; (cl:defmacro update-animations (type)
;;   `(update-animations_ (the (t:Proxy ,type) t:Proxy)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;      ECS Integration - Sound      ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (define-type-alias SoundMap (hm:HashMap String Sound))
  (define-type-alias SoundMapStore (Global SoundMap))
  (define-instance (Component SoundMapStore SoundMap))

  (define-type LoadSoundErr
    (SoundAlreadyFound String))

  (define-instance (into LoadSoundErr String)
    (define (into err)
      (match err
        ((SoundAlreadyFound key)
         (build-str "Already loaded sound keyed " key)))))

  (define-instance (Signalable LoadSoundErr)
    (define (error err)
      (error
       (as String err))))

  (declare load-and-store-sound ((MonadIo :m)
                                 (Into :s String)
                                 (Into :k String)
                                 (HasGetSet :w :m SoundMapStore SoundMap)
                                 => :s * :k -> SystemT :w :m (Result LoadSoundErr Sound)))
  (define (load-and-store-sound filename key)
    "Load sound at FILENAME and store it under KEY."
    (do
     (sound-map <- (get global-ent))
     (let key-str = (as String key))
     (do-if (opt:some? (hm:lookup sound-map key-str))
         (pure (Err (SoundAlreadyFound key-str)))
       (sound <- (load-sound filename))
       (set global-ent (hm:insert sound-map key-str sound))
       (pure (Ok sound)))))

  (declare load-and-store-sound# ((MonadIo :m)
                                  (Into :s String)
                                  (Into :k String)
                                  (HasGetSet :w :m SoundMapStore SoundMap)
                                  => :s * :k -> SystemT :w :m Sound))
  (define (load-and-store-sound# filename key)
    "Load sound at FILENAME and store it under KEY. Raises an error if sound has
already been loaded under KEY."
    (map r:ok-or-error (load-and-store-sound filename key)))

  (declare get-sound ((MonadIo :m)
                      (Into :k String)
                      (HasGet :w :m SoundMapStore SoundMap)
                      => :k -> SystemT :w :m (Optional Sound)))
  (define (get-sound key)
    "Get the loaded-sound stored under KEY."
    (do
     (sound-map <- (get global-ent))
     (pure (hm:lookup sound-map (as String key)))))

  (declare get-sound# ((MonadIo :m)
                       (Into :k String)
                       (HasGet :w :m SoundMapStore SoundMap)
                       => :k -> SystemT :w :m Sound))
  (define (get-sound# key)
    "Get the loaded-sound stored under KEY. Errors if not found."
    (map (fn (x) (opt:from-some "Could not find sound." x))
         (get-sound key)))

  (declare unstore-sound ((MonadIo :m)
                          (Into :k String)
                          (HasGetSet :w :m SoundMapStore SoundMap)
                          => :k -> SystemT :w :m Unit))
  (define (unstore-sound key)
    "Unload sound under KEY and remove it from the sound map."
    (do
     (sound-map <- (get global-ent))
     (let str-key = (as String key))
     (do-when-val (sound (hm:lookup sound-map str-key))
       (unload-sound sound)
       (set global-ent (hm:remove sound-map str-key)))))

  (declare unstore-all-sounds ((MonadIo :m)
                               (HasGetSet :w :m SoundMapStore SoundMap)
                               => SystemT :w :m Unit))
  (define unstore-all-sounds
    "Unload all sounds and unstore them."
    (do
     (sound-map <- (get global-ent))
     (let _ = (the SoundMap sound-map))
     (do-foreach (sound (hm:values-iter sound-map))
       (unload-sound sound))
     (set global-ent (the SoundMap hm:empty))))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;      ECS Integration - Music      ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (define-type-alias MusicMap (hm:HashMap String Music))
  (define-type-alias MusicMapStore (Global MusicMap))
  (define-instance (Component MusicMapStore MusicMap))

  (define-type LoadMusicErr
    (MusicAlreadyFound String))

  (define-instance (into LoadMusicErr String)
    (define (into err)
      (match err
        ((MusicAlreadyFound key)
         (build-str "Already loaded music keyed " key)))))

  (define-instance (Signalable LoadMusicErr)
    (define (error err)
      (error
       (as String err))))

  (declare load-and-store-music ((MonadIo :m)
                                 (Into :s String)
                                 (Into :k String)
                                 (HasGetSet :w :m MusicMapStore MusicMap)
                                 => :s * :k -> SystemT :w :m (Result LoadMusicErr Music)))
  (define (load-and-store-music filename key)
    "Load music at FILENAME and store it under KEY."
    (do
     (music-map <- (get global-ent))
     (let key-str = (as String key))
     (do-if (opt:some? (hm:lookup music-map key-str))
         (pure (Err (MusicAlreadyFound key-str)))
       (music <- (load-music-stream filename))
       (set global-ent (hm:insert music-map key-str music))
       (pure (Ok music)))))

  (declare load-and-store-music# ((MonadIo :m)
                                  (Into :s String)
                                  (Into :k String)
                                  (HasGetSet :w :m MusicMapStore MusicMap)
                                  => :s * :k -> SystemT :w :m Music))
  (define (load-and-store-music# filename key)
    "Load music at FILENAME and store it under KEY. Raises an error if music has
already been loaded under KEY."
    (map r:ok-or-error (load-and-store-music filename key)))

  (declare get-music ((MonadIo :m)
                      (Into :k String)
                      (HasGet :w :m MusicMapStore MusicMap)
                      => :k -> SystemT :w :m (Optional Music)))
  (define (get-music key)
    "Get the loaded-music stored under KEY."
    (do
     (music-map <- (get global-ent))
     (pure (hm:lookup music-map (as String key)))))

  (declare get-music# ((MonadIo :m)
                       (Into :k String)
                       (HasGet :w :m MusicMapStore MusicMap)
                       => :k -> SystemT :w :m Music))
  (define (get-music# key)
    "Get the loaded-music stored under KEY. Errors if not found."
    (map (fn (x) (opt:from-some "Could not find music." x))
         (get-music key)))

  (declare unstore-music ((MonadIo :m)
                          (Into :k String)
                          (HasGetSet :w :m MusicMapStore MusicMap)
                          => :k -> SystemT :w :m Unit))
  (define (unstore-music key)
    "Unload music under KEY and remove it from the music map."
    (do
     (music-map <- (get global-ent))
     (let str-key = (as String key))
     (do-when-val (music (hm:lookup music-map str-key))
       (unload-music-stream music)
       (set global-ent (hm:remove music-map str-key)))))

  (declare unstore-all-music ((MonadIo :m)
                              (HasGetSet :w :m MusicMapStore MusicMap)
                              => SystemT :w :m Unit))
  (define unstore-all-music
    "Unload all music and unstore them."
    (do
     (music-map <- (get global-ent))
     (let _ = (the MusicMap music-map))
     (do-foreach (music (hm:values-iter music-map))
       (unload-music-stream music))
     (set global-ent (the MusicMap hm:empty))))
  )
