(ns simulation.rigid-body.simple)

(def canvas (.getElementById js/document "whiteboard"))
(def ctx (.getContext canvas "2d"))
(def height (- (.-innerHeight js/window) 100))
(def width (- (.-innerWidth js/window) 20))

(defn setup [])

(defn draw
  []
  (. ctx (clearRect 0 0 (.-width canvas) (.-height canvas)))
  (set! (.-fillSstyle ctx) "#0066FF")
  (js/requestAnimationFrame draw))

