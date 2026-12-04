(cl:in-package :cl-user)
(defpackage :ecs/animations
  (:use
   #:coalton
   #:coalton-prelude
   #:ecs
   #:ecs/utils
   #:ecs/vectors
   #:ecs/raylib
   )
  (:local-nicknames
   (:t #:coalton-library/types))
  (:import-from #:io/monad-io
   :MonadIo)
  (:export
   #:Animation
   #:AnimationDiscrete
   #:Animation1D
   #:Animation2D

   #:calculate
   #:finished?
   #:finished-when
   #:never-finished
   #:compose-animations
   #:Combine
   #:combine
   #:combine-animations
   #:Blend
   #:blend
   #:blend-animations
   #:blend-animations-by

   #:AnimationComponent
   #:CAnimDiscrete
   #:CAnim1D
   #:CAnim2D
   #:start-animation
   #:start-animation-type
   #:update-animation
   #:update-animations_
   #:update-animations
   #:clear-animations_
   #:clear-animations

   #:clamp-1d
   #:sqrt-1d
   #:lerp-1d
   #:lerp-clamped-1d
   #:lerp-midpoint-1d
   #:lerp-midpoint-clamped-1d
   #:linear-back-and-forth-2d

   #:animate-x
   #:animate-y
   #:animate-xy
   )
  )

(in-package :ecs/animations)

(named-readtables:in-readtable coalton:coalton)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;        Animations - Core          ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (define-struct (Animation :t)
    (calculate (Single-Float -> :t))
    (finished? (Single-Float * :t -> Boolean)))

  (declare calculate (Animation :t * Single-Float -> :t))
  (define (calculate anim elapsed-time)
    "Calculate `anim` at `elapsed-time`."
    ((.calculate anim) elapsed-time))

  (declare finished? (Animation :t * Single-Float * :t -> Boolean))
  (define (finished? anim elapsed-time value)
    "Returns True if `anim` is finished at `elapsed-time` and `value`."
    ((.finished? anim) elapsed-time value))

  (define-type-alias AnimationDiscrete (Animation Integer))
  (define-type-alias Animation1D (Animation Single-Float))
  (define-type-alias Animation2D (Animation Vector2)))

(coalton-toplevel

  (declare finished-when (Animation :t * (Single-Float * :t -> Boolean) -> Animation :t))
  (define (finished-when (Animation calculate _) f-finished)
     "Set that an animation is finished when (Elapsed Time * Value -> Boolean)
returns True."
    (Animation calculate f-finished))

  (declare never-finished (Animation :t -> Animation :t))
  (define (never-finished (Animation calculate _))
    "Set that an animation will never be finished."
    (Animation calculate ƒ__.False))

  (declare compose-animations (Animation :t * Animation1D -> Animation :t))
  (define (compose-animations g f)
    "Return animation calculating g(f(elapsed-time)). Is finished when either
animation is finished."
    (Animation
     (fn (elapsed-time)
       (calculate g (calculate f elapsed-time)))
     (fn (elapsed-time outer-val)
       (let inner-time = (calculate f elapsed-time))
       (or (finished? g inner-time outer-val)
           (finished? f elapsed-time inner-time)))))

  (define-class (Combine :t)
    (combine (:t * :t -> :t)))

  (define-instance (Combine Integer)
    (inline)
    (define combine +))

  (define-instance (Combine Single-Float)
    (inline)
    (define combine +))

  (define-instance (Combine Vector2)
    (inline)
    (define combine v+))

  (declare combine-animations (Combine :t => Animation :t * Animation :t -> Animation :t))
  (define (combine-animations f g)
    "Combine animations `g` and `f`. For example, provide an animated Vector2 offset to
a Vector2 position. Is finished when either animation is finished."
    (Animation
     (fn (elapsed-time)
       (combine (calculate f elapsed-time)
                (calculate g elapsed-time)))
     ƒt_.(or (finished? f t (calculate f t))
             (finished? g t (calculate g t)))))

  (define-class (Blend :t)
    (blend
     "Combine values `a` and `b` by factor `k`, from [0, 1]. If `k` = 0, then returns `a.` If `k` = 1,
then returns `b`."
     (:t * :t * Single-Float -> :t)))

  (define-instance (Blend Single-Float)
    (inline)
    (define (blend a b k)
      (+ (* a (1- k))
         (* b k))))

  (define-instance (Blend Vector2)
    (inline)
    (define (blend a b k)
      (v+ (v* a (1- k))
          (v* b k))))

  (declare blend-animations (Blend :t => Animation :t * Animation :t * Single-Float -> Animation :t))
  (define (blend-animations a b k)
    "Weighted combination of `a` and `b` by factor `k`. If `k` = 0, then returns `a.`
If `k` = 1, then returns `b`. Intermediate values return a weighted combination.

Finishes when either blended animation is finished."
    (Animation
     (fn (t)
       (blend (calculate a t)
              (calculate b t)
              k))
     ƒt_.(or (finished? a t (calculate a t))
             (finished? b t (calculate b t)))))

  (declare blend-animations-by (Blend :t => Animation :t * Animation :t * Animation1D -> Animation :t))
  (define (blend-animations-by a b k)
    "Weighted combination of `a` and `b` by animated factor `k`. If `k` = 0, then returns `a.`
If `k` = 1, then returns `b`. Intermediate values return a weighted combination.

Finishes when either blended animation or the animated factor are finished."
    (Animation
     (fn (t)
       (blend (calculate a t)
              (calculate b t)
              (calculate k t)))
     ƒt_.(or (finished? a t (calculate a t))
             (finished? b t (calculate b t))
             (finished? k t (calculate k t)))))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;   Animations - ECS Integration    ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  (define-struct (AnimationComponent :t :c)
    "An AnimationComponent holds an animation and tracks the total time.
:c is used to differentiate the type so that one world can have different
components with the same animation type."
    (animation (Animation :t))
    (value :t)
    (elapsed-time Single-Float))

  (define-type-alias (CAnimDiscrete :c) (AnimationComponent Integer :c))
  (define-type-alias (CAnim1D :c) (AnimationComponent Single-Float :c))
  (define-type-alias (CAnim2D :c) (AnimationComponent Vector2 :c))

  (declare start-animation (Animation :t -> AnimationComponent :t :c))
  (define (start-animation anim)
    "Construct a new animation component starting at t = 0."
    (AnimationComponent
     anim
     (calculate anim 0.0)
     0.0)))

(defmacro start-animation-type (type-sym animation)
  "Construct a new animation component starting at t = 0."
  `(the
    ,type-sym
    (start-animation ,animation)))

(coalton-toplevel
  (declare update-animation (Single-Float * AnimationComponent :t :c -> AnimationComponent :t :c))
  (define (update-animation delta-time anim-comp)
    "Update the internal elapsed time and calculate the new value for an animation component."
    (let new-elapsed-time = (+ (.elapsed-time anim-comp) delta-time))
    (let new-val = (calculate (.animation anim-comp) new-elapsed-time))
    (AnimationComponent
     (.animation anim-comp)
     new-val
     new-elapsed-time))
  )

(coalton-toplevel
  (declare update-animations_ ((MonadIo :m)
                               (HasGetSetMembers :w :m :s (AnimationComponent :t :c))
                               => t:Proxy (AnimationComponent :t :c) -> SystemT :w :m Unit))
  (define (update-animations_ anim-cmp-prox)
    (do
     (delta-time <- get-frame-time)
     (cmap (fn (anim-cmp)
             (update-animation delta-time
                               (t:as-proxy-of anim-cmp
                                              anim-cmp-prox))))))
  )

(cl:defmacro update-animations (type)
  `(update-animations_ (the (t:Proxy ,type) t:Proxy)))

(coalton-toplevel
  ;; (declare clear-animations_ ((MonadIo :m)
  ;;                             (HasGetSetMembers :w :m :s (AnimationComponent :t :c))
  ;;                             => t:Proxy (AnimationComponent :t :c) -> SystemT :w :m Unit))
  (define (clear-animations_ anim-cmp-prox)
    "Clear all animations in the given component that are finished."
    (cmap (fn (anim-cmp)
            (let _ = (the (AnimationComponent :t :c) anim-cmp))
            (t:as-proxy-of anim-cmp anim-cmp-prox)
            (if (finished? (.animation anim-cmp) (.elapsed-time anim-cmp) (.value anim-cmp))
                None
                (Some anim-cmp)))))
  )

(cl:defmacro clear-animations (type)
  "Clear all animations in the given component that are finished."
  `(clear-animations_ (the (t:Proxy ,type) t:Proxy)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;            Animations             ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare clamp-1d (Single-Float &key (:finishes Boolean) -> Animation1D))
  (define (clamp-1d max &key (finishes False))
    "An animation that clamps to `max`. If `:finishes` is `True`, then finishes
the animation when it equals `max`."
    (Animation
     (fn (elapsed-time)
       (min elapsed-time max))
     (if finishes
         ƒ_v.(>= v max)
         ƒ__.False)))

  (declare sqrt-1d Animation1D)
  (define sqrt-1d
    "Get the square-root of the elapsed time. "
    (Animation
     (fn (elapsed-time)
       (sqrt elapsed-time))
     ƒ__.False))

  (declare lerp-1d (Single-Float * Single-Float * Single-Float &key (:finishes Boolean) -> Animation1D))
  (define (lerp-1d x-start x-end tot-time &key (finishes False))
    "An animation that goes from `x-start` to `x-end` in `tot-time`. If `:finishes` is `True`,
then finishes after `tot-time`. Otherwise keeps going at the same rate."
    (Animation
     (fn (elapsed-time)
       (let prop = (/ elapsed-time tot-time))
       (+ x-start (* prop (- x-end x-start))))
     (if finishes
         ƒt_.(> t tot-time)
         ƒ__.False)))

  (declare lerp-clamped-1d (Single-Float * Single-Float * Single-Float -> Animation1D))
  (define (lerp-clamped-1d x-start x-end tot-time)
    "An animation that goes from `x-start` to `x-end` in `tot-time`. If `:finishes` is `True,
then finishes after `tot-time`. Otherwise stops at X-END."
    (Animation
     (fn (elapsed-time)
       (if (< elapsed-time tot-time)
           (progn
             (let prop = (/ elapsed-time tot-time))
             (+ x-start (* prop (- x-end x-start))))
           x-end))
     ƒ__.False))

  (declare lerp-midpoint-1d (Single-Float * Single-Float * Single-Float * Single-Float
                             &key (:finishes Boolean)
                             -> Animation1D))
  (define (lerp-midpoint-1d x-start x-end start-val tot-time &key (finishes False))
    "An animation that goes from START-VAL to X-END at the rate it would take to go
from X-START to X-END in TOT-TIME. Keeps going past X-End at the same rate."
    (Animation
     (fn (elapsed-time)
       (let prop = (/ elapsed-time tot-time))
       (+ start-val (* prop (- x-end x-start))))
     (if finishes
         ƒ_v.(> v x-end)
         ƒ__.False)))

  (declare lerp-midpoint-clamped-1d (Single-Float * Single-Float * Single-Float * Single-Float -> Animation1D))
  (define (lerp-midpoint-clamped-1d x-start x-end start-val tot-time)
    "An animation that goes from START-VAL to X-END at the rate it would take to go
from X-START to X-END in TOT-TIME. Stops at X-END."
    (let clamp-fn =
      (if (< x-start x-end)
          min
          max))
    (Animation
     (fn (elapsed-time)
       (clamp-fn
        x-end
        (progn
          (let prop = (/ elapsed-time tot-time))
          (+ start-val (* prop (- x-end x-start))))))
     ƒ__.False))

  (declare linear-back-and-forth-2d (Vector2 * Vector2 * Single-Float
                                     &key (:finishes Boolean)
                                     -> Animation2D))
  (define (linear-back-and-forth-2d v-start v-end tot-time &key (finishes False))
    "An animation that goes from `v-start` to `v-end` in `tot-time`, then back
from `v-end` to `v-start` in `tot-time`. If `finishes` is `True`, then finishes after (2 * `tot-time`).
Otherwise repeats forever."
    (let finish-time = (* 2 tot-time))
    (Animation
     (fn (elapsed-time)
       (let norm-time = (mod elapsed-time (* 2 tot-time)))
       (if (< norm-time tot-time)
           (progn
             (let prop = (/ norm-time tot-time))
             (v+ v-start
                 (v* (v- v-end v-start) prop)))
           (progn
             (let prop = (/ (- norm-time tot-time) tot-time))
             (v+ v-end
                 (v* (v- v-start v-end) prop)))))
     (if finishes
         ƒt_.(> t finish-time)
         ƒ__.False)))

  (declare animate-x (Animation1D * Single-Float -> Animation2D))
  (define (animate-x anim-x y)
    "Convert `anim-x` to a 2D animation using constant y-value `y`. Finishes when `anim-x`
finishes."
    (Animation
     (fn (t)
       (vec2 (calculate anim-x t)
             y))
     (fn (t v)
       (finished? anim-x t (vx v)))))

  (declare animate-y (Animation1D * Single-Float -> Animation2D))
  (define (animate-y anim-y x)
    "Convert `anim-y` to a 2D animation using constant x-value `x`. Finishes when `anim-y`
finishes."
    (Animation
     (fn (t)
       (vec2 x
             (calculate anim-y t)))
     (fn (t v)
       (finished? anim-y t (vy v)))))

  (declare animate-xy (Animation1D * Animation1D -> Animation2D))
  (define (animate-xy anim-x anim-y)
    "Convert two 1D animations to a 2D animation. Finishes when either animation finishes."
    (Animation
     (fn (t)
       (vec2 (calculate anim-x t)
             (calculate anim-y t)))
     (fn (t v)
       (or (finished? anim-x t (vx v))
           (finished? anim-y t (vy v))))))
  )
