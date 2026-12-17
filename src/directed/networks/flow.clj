(ns directed.networks.flow
  (:require [directed.networks.network :as n]))

(defn divergence
  "Возвращает дивергенцию функции в вершине сети:
  исходящий поток минус входящий."
  [network f vertex]
  (- (reduce + 0
             (map f (n/outgoing-arcs network vertex)))
     (reduce + 0
             (map f (n/incoming-arcs network vertex)))))

(defn flow?
  "Проверяет, что функция является потоком:
  дивергенция во всех внутренних вершинах равна нулю."
  [network f]
  (every? #(zero? (divergence network f %))
          (n/internal-vertices network)))

(defn circulation?
  "Проверяет, что функция является циркуляцией:
  дивергенция во всех вершинах равна нулю."
  [network f]
  (every? #(zero? (divergence network f %))
          (n/vertices network)))

(defn flow-value
  "Возвращает мощность потока."
  [network f]
  {:pre [(flow? network f)]}
  (divergence network f (n/source network)))

(defn zero-flow?
  "Проверяет, что поток равен нулю на всех дугах."
  [network f]
  {:pre [(flow? network f)]}
  (every? #(zero? (f %))
          (n/arcs network)))

(defn positive-flow?
  "Проверяет, что поток является положительным (неотрицателен и не равен нулю)."
  [network f]
  {:pre [(flow? network f)]}
  (and (every? #(<= 0 (f %)) (n/arcs network))
       (not (zero-flow? network f))))

(defn add-flow
  "Возвращает сумму двух потоков."
  [f1 f2]
  (fn [a]
    (+ (f1 a) (f2 a))))

(defn subtract-flow
  "Возвращает разность двух потоков."
  [f1 f2]
  (fn [a]
    (- (f1 a) (f2 a))))