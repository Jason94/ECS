(cl:in-package :cl-user)
(defpackage :ecs/examples/animations
  (:use
   #:coalton
   #:coalton-prelude
   #:coalton-library/classes
   #:coalton-library/experimental/do-control-core
   #:io/monad-io
   #:io/term
   #:io/simple-io
   #:ecs
   #:ecs/vectors
   #:ecs/utils
   #:ecs/common-components
   #:ecs/raylib
   #:ecs/animations)
  (:import-from #:coalton/experimental/do-control-loops
   #:do-loop-do-while)
  (:export
   #:play))

(in-package :ecs/examples/animations)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (define-type PositionAnimation_)
  (define-type-alias PositionAnimation (CAnim2D PositionAnimation_))
  (define-instance (Component (MapStore PositionAnimation) PositionAnimation))

  (define-world World
    ((Global EntityCounter)
     (MapStore Position)
     (MapStore Angle)
     (MapStore DrawShape)
     (MapStore PositionAnimation)))

  (define-type-alias (System_ :a) (System World :a))

  (inline)
  (declare get-animation-position (PositionAnimation -> Vector2))
  (define (get-animation-position anim)
    (.value anim))

  (declare update-positions-from-animation (System_ Unit))
  (define update-positions-from-animation
    (cmap
     (fn (pos-anim)
       (Position (get-animation-position pos-anim)))))

  (declare animated-circle (Animation2D -> System_ Unit))
  (define (animated-circle pos-anim)
    (new-entity_
     (Tuple
      (start-animation-type
       PositionAnimation
       pos-anim)
      (DrawShape (Circle 5.0) (color :maroon) Fill))))
  )

(cl:defun play ()
  (coalton
   (run-io!
    (do-with-window (WindowConfig 800 800 "Raylib Test" 60)
      (w <- init-world)
      (do-run-with w
        (animated-circle
         (linear-back-and-forth-2d (vec2 100.0 100.0)
                                   (vec2 200.0 200.0)
                                   2.5))
        (animated-circle
         (linear-back-and-forth-2d (vec2 300.0 100.0)
                                   (vec2 400.0 200.0)
                                   5.0))
        (animated-circle
         (animate-y (lerp-1d 250.0 350.0 2.5)
                    100.0))
        (do-loop-do-while window-should-not-close
          (update-animations PositionAnimation)
          update-positions-from-animation
          (do-with-drawing
            (clear-background (color :raywhite))
            draw-all-shapes)
          (clear-animations PositionAnimation)
          ))))))
