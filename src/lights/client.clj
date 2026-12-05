(ns lights.client
  "This is the protocol we use to talk to different lighting systems. In
  general, each system has a stateful client which can list light information
  and set the state of lights. It can also produce a Clojure data structure,
  `settings`, which contains information needed to open a fresh connection of
  the same type.

  We need to store a good deal of persistent state between runs: what clients
  exist, how each one connects to the lighting system, what lights they have,
  and so on. We call this a config map. We use a config map to inflate actual
  network clients when the program starts. When the program exits, we tear the
  clients down and save each one's current config. This lets clients persist
  state they might need for the next run.

  Lights are managed through several *clients*: for example, some over Hue's
  HTTP API, others through DMX, others through Bluetooth, and so on. We specify
  a client's configuration in a config map. The only mandatory key is :type;
  the other fields are implementation-dependent.

  Each light is represented as a map like so:

      {:name       [:living-room :TV :left]
       :id         Data required by the client to identify this light
       :on?        true
       :color      A Color object
       :gradient   A vector of Color objects. If this key is absent, the
                   light can't do gradients.}

  When writing, we also can include:

      {...
       :transition-time  How long, in milliseconds, should the transition to the
                         next state take?}

  Light names are vectors which provide a hierarchical path from large groups
  to single lights. We use these groups to assign similar colors and
  lightnesses to lights that are within the same fixture more often."
  (:require [clojure.pprint :refer [pprint]]))

(defprotocol Client
  (config [_]
          "Returns the current configuration map for this client.")

  (setup! [_]
         "Called on startup. Returns a new Client.")

  (teardown! [_]
             "Called on shutdown, before saving the client's config.")

  (get-lights [_]
              "Reads the current state of each light. Returns a map of light
              names to light maps.")
  (set-lights! [_ light-map]
               "Applies changes to lights. Takes a map of light names to light
               maps, and set the lights to those values. Partial updates are
               merged into whatever the current state is."))

(defmulti client
  "Constructs a new client from a client config map like:

    {:type :hue ...}

  Each client implementation registers their constructor here."
  :type)

(defrecord Poly [; A map of client ID to Client
                 clients]
  Client
  (config [_]
    {:type :poly
     :clients (reduce (fn [m [id client]]
                        (assoc m id (config client)))
                      {}
                      clients)})

  (setup! [this]
    (->> clients
         (pmap (juxt key (comp setup! val)))
         (into {})
         (Poly.)))

  (teardown! [this]
    (->> (vals clients)
         (pmap teardown!)
         dorun))

  (get-lights [this]
    (->> clients
         (pmap (fn [[client-id client]]
                 (->> (get-lights client)
                      ; Wrap all IDs with the client ID
                      (reduce (fn [m [id light]]
                                (let [id' [client-id id]]
                                  (assoc m id' (assoc light :id id'))))
                              {}))))
         (reduce (partial merge-with
                          (fn [l1 l2]
                            (throw (IllegalStateException.
                                     (str "Two lights with same name:\n"
                                          (pr-str l1) "\n"
                                          (pr-str l2))))))
                 {})))

  (set-lights! [this lights]
    (->> (group-by (comp first key) lights)
         (pmap (fn [[client-id lights]]
                 (let [client (clients client-id)]
                   (assert client (str "No client for " (pr-str client-id)))
                   (->> lights
                        (reduce (fn [m [id light]]
                                  (let [id' (second id)]
                                    (assoc m id' (assoc light :id id'))))
                                {})
                        (set-lights! client)))))
         dorun)))

(defn poly-client
  "A polyclient joins together several different clients and fans out requests
  to each of them. Its config map looks like:

    {:type :poly
     :clients {:hue {:type :hue
               :address \"10.0.0.14\"
               :address \"...\"
               ...}
              :sag {:type    :smart-and-green
                    :network {...}
                    :lights  {...}}}}"
  [config]
  (->> (:clients config)
       (reduce (fn [m [id config]]
                 (assoc m id (client config)))
               {})
       (Poly.)))

(defmethod client :poly
  [config]
  (poly-client config))

(defn gradient?
  "Does a light map support a gradient?"
  [light]
  (contains? light :gradient))
