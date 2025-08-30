#lang racket

(require 2htdp/image)
(require 2htdp/universe)
(require racket/local)

;; Constants
(define WIDTH 640)
(define HEIGHT 480)
(define HALF-WIDTH (/ WIDTH 2))
(define HALF-HEIGHT (/ HEIGHT 2))
(define FOV 60)
(define HALF-FOV (/ FOV 2))
(define SPEED 0.5)
(define -SPEED (* -1 SPEED))
(define ROTATION-SPEED 5.0)
(define -ROTATION-SPEED (* -1 ROTATION-SPEED))
(define RAY-INCREMENT-ANGLE (/ FOV WIDTH))
(define PRESICSION 32)
(define LINE-WIDTH 1)
(define MTS (empty-scene WIDTH HEIGHT))
(define MAP (list 
             (list 1 1 1 1 1 1 1 1 1 1)
             (list 1 0 0 0 0 0 0 0 0 1)
             (list 1 0 0 0 0 0 0 0 0 1)
             (list 1 0 0 2 2 0 2 0 0 1)
             (list 1 0 0 2 0 0 2 0 0 1)
             (list 1 0 0 2 0 0 2 0 0 1)
             (list 1 0 0 2 0 2 2 0 0 1)
             (list 1 0 0 0 0 0 0 0 0 1)
             (list 1 0 0 0 0 0 0 0 0 1)
             (list 1 1 1 1 1 1 1 1 1 1)))

(define-struct world-state (player-x player-y player-angle))

(define (add-x world-state value)
  (make-world-state (+ value (world-state-player-x world-state))
                    (world-state-player-y world-state)
                    (world-state-player-angle world-state)))

(define (add-y world-state value)
  (make-world-state (world-state-player-x world-state)
                    (+ value (world-state-player-y world-state))
                    (world-state-player-angle world-state)))

(define (add-rotation world-state value)
  (make-world-state (world-state-player-x world-state)
                    (world-state-player-y world-state)
                    (+ value (world-state-player-angle world-state))))

(define (add-xy world-state x-value y-value)
  (add-y (add-x world-state x-value) y-value))

(define (check-collision old-world-state new-world-state)
  (if (= 0 (get2d 
            (floor (world-state-player-x new-world-state))
            (floor (world-state-player-y new-world-state))
            MAP))
      new-world-state
      old-world-state))

(define-struct vector (x y))

(define BACKDROP 
  (overlay/align "left" "top"
                 (rectangle WIDTH HALF-HEIGHT "solid" "lightblue")
                 (overlay/align "left" "bottom"
                                (rectangle WIDTH HALF-HEIGHT "solid" "green")
                                MTS)))

;; Utils
;; -------------------------------------

;; Number -> Number
;; convert degrees to radians
(define (degrees-to-radians degree)
  (* degree (safe-divide pi 180)))

(define (safe-divide a b)
  (cond [(= 0 b) 10000000000]
        [else (/ a b)]))

(define (ver-line x height color image)
  (place-image
   (rectangle LINE-WIDTH height "solid" color)
   x
   HALF-HEIGHT
   image))

(define (get c i l)
  (if (= c i)
      (first l)
      (get (+ 1 c) i (rest l))))

(define (get2d x y l)
  (get 0 x (get 0 y l)))

(define (sign number)
  (cond [(< number 0) -1]
        [else 1]))
;; -------------------------------------

(define (handle-key world-state key)
  (cond [(key=? key "w") 
         (check-collision 
          world-state 
          (add-xy
           world-state 
           (* (cos 
               (degrees-to-radians
                (world-state-player-angle world-state))) 
              SPEED)
           (* (sin
               (degrees-to-radians
                (world-state-player-angle world-state))) 
              SPEED)))]
        [(key=? key "s") 
         (check-collision 
          world-state 
          (add-xy
           world-state 
           (* (cos 
               (degrees-to-radians
                (world-state-player-angle world-state))) 
              -SPEED)
           (* (sin
               (degrees-to-radians
                (world-state-player-angle world-state))) 
              -SPEED)))]
        [(key=? key "a") (add-rotation world-state -ROTATION-SPEED)]
        [(key=? key "d") (add-rotation world-state ROTATION-SPEED)]
        [else world-state]))


;; World-State -> World-State
;; adance the world without changing any state
(define (do-nothing world-state)
  (write world-state))

;; World-State -> World-State
;; rotate in place
(define (look-cool world-state)
  (make-world-state (world-state-player-x world-state)
                    (world-state-player-y world-state)
                    (+ 1 (world-state-player-angle world-state))))


;; World-State -> Image
;; kick off raycasting and return next frame 
(define (render world-state)
  (raycast-dda 
   world-state 
   (- (world-state-player-angle world-state) HALF-FOV) 
   0 
   BACKDROP))

;; World-State Number Natural Image -> Image
;; Do the raycasting and produde the next frame
#;
(define (raycast world-state ray-angle ray-count image)
  (if (<= ray-count (safe-divide WIDTH LINE-WIDTH))
      (raycast
       world-state
       (+ ray-angle RAY-INCREMENT-ANGLE) 
       (+ 1 ray-count) 
       (follow-ray 
        world-state 
        ray-count
        ray-angle 
        (world-state-player-x world-state)
        (world-state-player-y world-state)
        image))
      image))

;; World-State Number Number Number -> Number
;; Follow a ray until a collision and return the image with th
#;
(define (follow-ray world-state ray-count ray-angle x y image)
  (if (not (hit? x y MAP))
      (follow-ray 
       world-state
       ray-count
       ray-angle 
       (+ x (safe-divide (cos (degrees-to-radians ray-angle)) PRESICSION))
       (+ y (safe-divide (sin (degrees-to-radians ray-angle)) PRESICSION))
       image)
      (ver-line 
       (* ray-count LINE-WIDTH)
       (* 2 (floor (safe-divide HALF-HEIGHT
                      (fish-eye-fix 
                       world-state 
                       ray-angle 
                       (sqrt (+ (sqr (- (world-state-player-x world-state) x))
                                (sqr (- (world-state-player-y world-state) y))))))))
       (get-color false (get2d (floor x) (floor y) MAP))
       image)))

;; World-State Number Natural Image -> Image
;; Do the raycasting and produde the next frame
(define (raycast-dda world-state ray-angle ray-count image)
  (if (<= ray-count (safe-divide WIDTH LINE-WIDTH))
      (raycast-dda 
       world-state
       (+ ray-angle RAY-INCREMENT-ANGLE) 
       (+ 1 ray-count) 
       (follow-ray-dda 
        world-state 
        ray-count
        ray-angle 
        (world-state-player-x world-state)
        (world-state-player-y world-state)
        (let ([ro (make-vector (world-state-player-x world-state) (world-state-player-y world-state))]
              [rd (make-vector (cos (degrees-to-radians ray-angle)) (sin (degrees-to-radians ray-angle)))]) 
          (let ([ro-fract-x (- (vector-x ro) (floor (vector-x ro)))]
                [ro-fract-y (- (vector-y ro) (floor (vector-y ro)))]
                [distBetweenRows (sqrt (+ 1 (* (safe-divide (vector-x rd) (vector-y rd)) (safe-divide (vector-x rd) (vector-y rd)))))]
                [distBetweenCols (sqrt (+ 1 (* (safe-divide (vector-y rd) (vector-x rd)) (safe-divide (vector-y rd) (vector-x rd)))))])
            (make-vector (if (< (vector-x ro) 0)
                             (* ro-fract-x distBetweenCols) ;; true
                             (* (- 1 ro-fract-x) distBetweenCols)) ;; false
                         (if (< (vector-y ro) 0)
                             (* ro-fract-y distBetweenRows) ;; true
                             (* (- 1 ro-fract-y) distBetweenRows))))) ;; false 
        false
        image))
       image))

  (define (follow-ray-dda world-state ray-count ray-angle current-x current-y distToVec added-x-last image)
    (let ([ro (make-vector (world-state-player-x world-state) (world-state-player-y world-state))]
          [rd (make-vector (cos (degrees-to-radians ray-angle)) (sin (degrees-to-radians ray-angle)))])
      (let ([distBetweenRows (sqrt (+ 1 (* (safe-divide (vector-x rd) (vector-y rd)) (safe-divide (vector-x rd) (vector-y rd)))))]
            [distBetweenCols (sqrt (+ 1 (* (safe-divide (vector-y rd) (vector-x rd)) (safe-divide (vector-y rd) (vector-x rd)))))])
        (cond [(hit? current-x current-y MAP)
               (ver-line
                (* ray-count LINE-WIDTH)
                (* 2 (floor (safe-divide HALF-HEIGHT
                               (fish-eye-fix
                                world-state
                                ray-angle
                                (if added-x-last
                                    (vector-x distToVec)
                                    (vector-y distToVec))))))
                (get-color added-x-last (get2d (floor current-x) (floor current-y) MAP))
                image)]
              [(< (vector-y distToVec) (vector-x distToVec)) 
               (follow-ray-dda
                world-state
                ray-count
                ray-angle
                current-x
                (+ (sign (vector-y rd)) current-y)
                (make-vector (vector-x distToVec) (+ distBetweenRows (vector-y distToVec)))
                false
                image)]
              [else
               (follow-ray-dda
                world-state
                ray-count
                ray-angle
                (+ (sign (vector-x rd)) current-x)
                current-y
                (make-vector (+ distBetweenCols (vector-x distToVec)) (vector-y distToVec))
                true
                image)]))))

  (define (hit? x y MAP)
    (not (= 0 (get2d (floor x) (floor y) MAP))))

  (define (get-color shaded-color? number)
    (cond [(= number 1) (if shaded-color? "blue" "blue")]
          [(= number 2) (if shaded-color? "red" "red")]))

  (define (fish-eye-fix world-state ray-angle distance)
    (* distance 
       (cos (degrees-to-radians 
             (- ray-angle (world-state-player-angle world-state))))))

  (big-bang
      (make-world-state 1 1 90)
    (to-draw render)
    (on-key handle-key))
