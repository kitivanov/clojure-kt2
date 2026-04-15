(ns plotter)

(def color-names
  {:black "черный"
   :red "красный"
   :green "зеленый"})

(def initial-state
  {:position {:x 0 :y 0}
   :angle 0
   :color :black
   :carriage :up})

(defn calc-new-position [distance angle {:keys [x y]}]
  (let [rad (* angle (/ Math/PI 180.0))]
    {:x (Math/round (+ x (* distance (Math/cos rad))))
     :y (Math/round (+ y (* distance (Math/sin rad))))}))

(defn draw-line [printer from to color]
  (printer (str "...Чертим линию из (" (:x from) ", " (:y from)
                ") в (" (:x to) ", " (:y to)
                ") используя " (color-names color) " цвет.")))

(defn move [state printer distance]
  (let [from (:position state)
        to (calc-new-position distance (:angle state) from)]

    (if (= (:carriage state) :down)
      (draw-line printer from to (:color state))
      (printer (str "Передвигаем на " distance " от точки (" (:x from) ", " (:y from) ")")))

    (assoc state :position to)))

(defn turn [state printer angle]
  (printer (str "Поворачиваем на " angle " градусов"))
  (update state :angle #(mod (+ % angle) 360)))

(defn carriage-up [state printer]
  (printer "Поднимаем каретку")
  (assoc state :carriage :up))

(defn carriage-down [state printer]
  (printer "Опускаем каретку")
  (assoc state :carriage :down))

(defn set-color [state printer color]
  (printer (str "Устанавливаем " (color-names color) " цвет"))
  (assoc state :color color))

(defn set-position [state printer position]
  (printer (str "Устанавливаем позицию (" (:x position) ", " (:y position) ")"))
  (assoc state :position position))



(defn draw-triangle [state printer size]
  (let [state (carriage-down state printer)]
    (carriage-up
      (reduce
        (fn [acc _]
          (-> acc
              (move printer size)
              (turn printer 120)))
        state
        (range 3))
      printer)))

(defn draw-square [state printer size]
  (let [state (carriage-down state printer)]
    (carriage-up
      (reduce
        (fn [acc _]
          (-> acc
              (move printer size)
              (turn printer 90)))
        state
        (range 4))
      printer)))

(defn -main []
  (let [printer println
        final-state
        (-> initial-state
            (draw-triangle printer 100)
            (set-position printer {:x 10 :y 10})
            (set-color printer :red)
            (draw-square printer 80))]))

(-main)
