(ns lights.client.smartandgreen
  "A client for Smart and Green BTLE lights. See that library's docs for the
  persisted state, including things like the mesh network's keys and nonce."
  (:require [clojure.string :as str]
            [clojure.tools.logging :refer [info warn error]]
            [lights [client :as client :refer [Client]]
                    [color :as c]
                    [util :as util]]
            [smartandgreen [client :as sg]
                           [core :as sg-core]])
  (:import (java.io Closeable)))

(def default-state
  "We can't query lights yet, so on first run we assume their state looks like
  this."
  {:on? false, :hue 0, :saturation 0, :level 100})

(defn sg->color
  "Turns a smartandgreen map with hue (0-359), saturation (0-100), and level
  (0-100) into an HSV Color."
  [{:keys [hue saturation level]}]
  (c/hsv (/ hue 360) (/ saturation 100) (/ level 100)))

(defn color->sg
  "Convers a Color into a smartandgreen {:hue :saturation :level} map."
  [color]
  (let [{:keys [h s v]} (c/->hsv color)]
    {:hue        (mod (* 360.0 h) 360)
     :saturation (* 100.0 (c/clamp s))
     :level      (* 100.0 (c/clamp v))}))

(defn sg-state->config
  "Turns a smartandgreen state map into this client's config map."
  [state]
  (-> state
      (assoc :type :smart-and-green)
      ; We'll strip out the light states
      (update :lights update-vals (fn [light] (dissoc light :state)))))

;; A lights Client for the Smart and Green lamps. Basically a small wrapper
;; around a smartandgreen client.
(defrecord SmartAndGreenClient [sg-client]
  Client
  (config [_]
    (sg-state->config (sg/state sg-client)))

  (setup! [this]
    this)

  (teardown! [_]
    (when sg-client
      (.close ^Closeable sg-client)))

  (get-lights [_]
    (reduce (fn [m [name light]]
              (let [state (merge default-state (:state light))]
                (assoc m name {:name  (util/parse-light-name name)
                               :id    name
                               :on?   (:on? state)
                               :color (sg->color state)})))
            {}
            (:lights (sg/state sg-client))))

  (set-lights! [_ lights]
    (sg/set-states!
      sg-client
      (reduce (fn [m [id {:keys [on? color]}]]
                (assoc m id (merge {:on? (boolean on?)}
                                   (when color
                                     (color->sg color)))))
              {}
              lights)
      (->> (vals lights)
           (keep :transition-time)
           (reduce max 0)))))

(defmethod client/client :smart-and-green
  [config]
  (-> config
      (dissoc :type)
      sg/client
      (SmartAndGreenClient.)))

(defn discover-cmd
  "Scans 5 seconds for nearby lamps and prints them. Takes a client config map,
  which we use to tell which lamps are already paired."
  [config]
  (println "Scanning for Smart and Green lamps...")
  (doseq [{:keys [address name rssi light]}
          (sg-core/discover (dissoc config :type) {:duration-ms 5000})]
    (println address name rssi "dBm"
             (if light
               (str "paired as " (pr-str light))
               "unpaired"))))

(defn name-lamp!
  "Takes a smartandgreen client and a lamp address. On stdout, asks what to
  call that lamp, while blinking it for a few seconds. Mutates sg-client."
  [sg-client address]
  (let [blink? (atom true)
        blinker
        (future
          (try
            ;; One flash per call, so the loop stops within about one
            ;; flash (1.4 s) of a name being entered, freeing the client
            ;; for the next pairing.
            (while @blink?
              (sg/blink! sg-client address 0 {:times 1}))

            (catch clojure.lang.ExceptionInfo e
              (println "Couldn't blink lamp:" (.getMessage e)
                       (pr-str (:errors (ex-data e)))))
            (catch Throwable t
              (error t "Unexpected error blinking lamp!"))))]
    (try
      (loop []
        (println "What would you like to call this lamp? For instance, \"Dinosaur Egg 2\".")
        (print "> ")
        (flush)
        (if-let [name (read-line)]
          (cond ; Blank, retry
                (re-find #"^\s+$" name)
                (recur)

                ; Light taken
                (sg-core/find-light (sg/state sg-client) name)
                (do (println (pr-str name)
                             "is already assigned to a different light")
                    (recur))

                ; Cool
                :else
                (sg/rename! sg-client address name))))
      (finally
        (reset! blink? false)))))

(defn pair-cmd!
  "Takes a client config map. Opens a client and interactively pairs nearby
  unpaired lamps, prompting for names. Returns a resulting client config map."
  [config]
  (with-open [client (sg/client (merge {:lights {}}
                                       (dissoc config :type)))]
    (loop [skip? #{}]
      (println "Scanning for unpaired lamps...")
      ; Pick a lamp
      (if-let [{:keys [address]}
               (->> (sg-core/discover (sg/state client) {:duration-ms 3000})
                    (remove :paired?)
                    (remove (comp skip? :address))
                    first)]
        ; First pair the lamp
        (let [paired? (try (println "Pairing" address "...")
                           (sg/pair! client address address)
                           true
                           (catch Exception e
                             (println "Couldn't pair" address "("
                                      (.getMessage e) "); skipping.")
                             false))]
          (if paired?
            ; Great, name it
            (do (name-lamp! client address)
                (recur skip?))
            ; Failed
            (recur (conj skip? address))))
        ; Done!
        (println "All available lamps paired.")))
    (sg-state->config (sg/state client))))
