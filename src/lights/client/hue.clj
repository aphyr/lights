(ns lights.client.hue
  "Talks to the Hue API."
  (:refer-clojure :exclude [get])
  (:require [clojure [pprint :refer [pprint]]]
            [clojure.tools.logging :refer [info warn]]
            [clj-http.client :as http]
            [cheshire.core :as json]
            [lights [client :as client :refer [Client]]
                    [color :as c]
                    [util :as util]]
            [slingshot.slingshot :refer [try+ throw+]])
  (:import (io.github.zeroone3010.yahueapi Color
                                           HueBridge
                                           HueBridgeConnectionBuilder)
           (io.github.zeroone3010.yahueapi.v2 Hue
                                              Light
                                              LightImpl)
           (io.github.zeroone3010.yahueapi.discovery
             HueBridgeDiscoveryService
             HueBridgeDiscoveryService$DiscoveryMethod)
           (java.util.function Consumer)))

(def global-zone-name
  "The name of the special global zone, which we use to control all lights at
  once."
  "global")

(def global-scene-name
  "The name we use for the special global scene."
  "global")


(defn discover
  "Discovers a Hue bridge, returning its IP or nil."
  []
  (println "Discovering a Hue bridge...")
  (when-let [bridge (-> (HueBridgeDiscoveryService.)
                        (.discoverBridges
                          (reify Consumer (accept [_ _]))
                          (make-array HueBridgeDiscoveryService$DiscoveryMethod
                                      0))
                        .get
                        first)]
    (.getIp bridge)))

(defn create-api-key!
  "Takes a bridge IP and an app name, and returns an API key."
  ([bridge-ip]
   (create-api-key! bridge-ip "clojure lights"))
  ([bridge-ip app-name]
   (assert (string? bridge-ip))
   (println "Setting up app on Hue bridge" bridge-ip)
   (let [fut (.. (HueBridgeConnectionBuilder. bridge-ip)
                 (initializeApiConnection app-name))]
     (println "Press the button on your bridge to continue...")
     (.get fut))))

(defn discover-cmd
  "Looks for a Hue bridge and prints its address to stdout."
  []
  (if-let [addr (discover)]
    (println "Hue bridge: " addr)
    (println "No Hue bridge found")))

(defn pair-cmd!
  "Creates an API key on the Hue bridge atthe given address (discovering one if
  nil). Asks you to press the button, then returns a new client config map."
  [address]
  (let [bridge (or address
                   (discover)
                   (throw (ex-info "No Hue bridge found; pass --address" {})))]
    (println "Paired Hue bridge" bridge)
    {:type    :hue
     :user    (create-api-key! bridge)
     :address bridge}))

(defn req!
  "Makes an HTTP request to the API. Takes a Client, a path under /clip/,
  and a map to merge in to clj-http's options."
  [client path opts]
  (info "req" path opts)
  (let [r (http/request
            (merge {:url (str "https://" (:address client) "/clip/" path)
                    :insecure? true
                    :headers {:hue-application-key (:user client)}
                    :as :json
                    :coerce :unexceptional
                    }
                   opts))
        body (:body r)]
    (when (seq (:errors r))
      (throw+ {:type :hue
               :client client
               :path path
               :opts opts
               :errors (:errors r)}))
    (:data body)))

(defn get
  "Makes an HTTP get request."
  ([client path]
   (get client path {}))
  ([client path opts]
   (req! client path (assoc opts :method :get))))

(defn put!
  "Makes an HTTP put request."
  ([client path]
   (put! client path {}))
  ([client path opts]
   (put! client path opts nil))
  ([client path opts body]
   (if body
     (req! client path (assoc opts
                              :method       :put
                              :content-type :json
                              :body         (json/generate-string body)))
     (req! client path (assoc opts
                             :method :put)))))

(defn post!
  "Makes an HTTP post request."
  ([client path opts]
   (post! client path (assoc opts :method :post) nil))
  ([client path opts body]
   (req! client path (assoc opts
                            :method       :post
                            :content-type :json
                            :body         (json/generate-string body)))))

(defn delete!
  "Makes an HTTP delete request."
  ([client path]
   (delete! client path {}))
  ([client path opts]
   (req! client path (assoc opts :method :delete))))

(defn light-ids
  "The IDS of all lights. Cached in the client when possible."
  [client]
  (or (:light-ids @(:cache client))
      (let [light-ids (keys (client/get-lights client))]
        (swap! (:cache client) assoc :light-ids light-ids)
        light-ids)))

(defn light!
  "Applies an update to a particular light by ID. See
  https://developers.meethue.com/develop/hue-api-v2/api-reference/#resource_light__id__put. For instance:

    (h/light! c tv
      {:dimming {:brightness (rand-int 100)}
       :dynamics {:duration 4000}
       :color {:xy {:x (rand) :y (rand)}}})"
  [client {:keys [id on? color transition-time]}]
  (let [color (c/->hue color)]
    (put! client (str "v2/resource/light/" id) {}
          {; HUE LIGHTS / PEOPLE / OH OH OOOOHHHH
           :on      {:on (boolean on?)}
           :dimming {:brightness (:bri color)}
           :color {:xy {:x (:x color)
                        :y (:y color)}}
           :dynamics {:duration (or transition-time 0)}})))

(defn service-groups
  "Returns all service groups."
  [client]
  (get client "v2/resource/service_group" {}))

(defn grouped-lights
  "Returns all grouped light services."
  [client]
  (get client "v2/resource/grouped_light"))

(defn scenes
  "Lists all scenes."
  [client]
  (get client "v2/resource/scene"))

(defn bridges
  "Lists all bridges."
  [client]
  (get client "v2/resource/bridge"))

(def default-bridge
  "A memoized, default bridge."
  (memoize (fn [client] (first (bridges client)))))

(defn bridge-homes
  "Lists all bridge homes."
  [client]
  (get client "v2/resource/bridge-homes"))

(defn zones
  "Lists all zones."
  [client]
  (get client "v2/resource/zone"))

(defn create-zone!
  "Creates a zone containing the given set of light IDs."
  [client name archetype light-ids]
  (post! client "v2/resource/zone" {}
         {:type "zone"
          :metadata {:name      name
                     :archetype archetype}
          :children (mapv (fn [id]
                            {:rid   id
                             :rtype "light"})
                          light-ids)}))

(defn delete-zone!
  "Deletes a zone by ID."
  [client id]
  (delete! client (str "v2/resource/zone/" id)))

(defn global-zone
  "Finds the global zone in the bridge, or nil if one doesn't exist."
  [client]
  (->> (zones client)
       (filter (fn [zone]
                 (= global-zone-name (:name (:metadata zone)))))
       first))

(defn ensure-global-zone!
  "Finds or creates the special global zone, and updates it to include every
  light we know about. Returns the ID of the zone. As a side effect, records
  the global zone ID in the config's cache, under :global-zone-id."
  [client]
  (let [light-ids (light-ids client)
        zone      (global-zone client)
        id (if-let [zone-id (:id zone)]
             ; Update if necessary
             (do (when (not= (set light-ids)
                             (set (map :rid (:children zone))))
                   (info "Updating global zone with new lights")
                   (put! client (str "v2/resource/zone/" zone-id) {}
                         {:children (mapv (fn [id]
                                            {:rtype "light", :rid id})
                                          light-ids)}))
                 (:id zone))

             ; Create
             (do (info "Creating global zone")
                 (-> client
                     (create-zone! global-zone-name "home" light-ids)
                     first
                     :rid)))]
    (swap! (:cache client) assoc :global-zone-id id)
    id))

(defn delete-global-zone!
  "Cleans up the global zone. As a side effect, clears the global zone ID from
  the config cache."
  [client]
  (when-let [id (:id (global-zone client))]
    (swap! (:cache client) dissoc :global-zone-id)
    (delete-zone! client id)))

(defn scenes
  "Lists all scenes."
  [client]
  (get client "v2/resource/scene"))

(defn create-scene!
  "Creates a new scene. Takes a map of light IDs to state updates for each
  light."
  [client name states]
  (let [gzid (:global-zone-id @(:cache client))
        _ (assert gzid "No global zone ID! Did you forget to ensure-global-zone!?")
        r (post! client "v2/resource/scene" {}
                 {:actions (mapv (fn [[id state]]
                                   {:target {:rid id, :rtype "light"}
                                    :action state})
                                 states)
                  :metadata {:name  name
                             :image {; how do you even get one of these
                                     :rid "b90c8900-a6b7-422c-a5d3-e170187dbf8c"
                                     :rtype "public_image"}}
                  :group {:rtype "zone"
                          :rid   gzid}})]
    r))

(defn global-scene
  "Finds the global scene in the Hue API, or nil."
  [client]
  (->> (scenes client)
       (filter (fn [scene]
                 (= global-scene-name (:name (:metadata scene)))))
       first))

(defn ensure-global-scene!
  "Finds or creates the special global scene, returning its ID. As a side
  effect, caches that ID in :global-scene-id in the config's cache."
  [client]
  (let [id (or (:id (global-scene client))
               (do (info "Creating global scene")
                   (-> (create-scene! client global-scene-name
                                      ; By default, every light off
                                      (->> (light-ids client)
                                           (map (fn [id] [id {:on {:on false}}]))
                                           (into {})))
                       first
                       :rid)))]
    (swap! (:cache client) assoc :global-scene-id id)
    id))

(defn set-global-scene!
  "Takes a config and a lights map. Sets the global scene's actions to those."
  [client lights]
  (let [sid (:global-scene-id @(:cache client))
        _ (assert sid "No global scene ID in cache; did you call ensure-global-scene!?")]
    (put! client (str "v2/resource/scene/" sid) {}
          {:actions
           (mapv (fn [{:keys [id on? color gradient] :as light}]
                   {:target {:rid id, :rtype "light"}
                    :action
                    (cond
                      ; Apply gradient
                      gradient
                      (let [points (mapv c/->hue gradient)]
                        {:on {:on (boolean on?)}
                         ; Uh, maximum I guess?
                         :dimming
                         {:brightness (->> points
                                           (map :bri)
                                           (reduce max 0))}
                         :gradient {:points (->> points
                                                 (mapv (fn [{:keys [x y]}]
                                                         {:color
                                                          {:xy {:x x
                                                                :y y}}})))}})
                      ; Apply color
                      color
                      (let [color (c/->hue color)]
                        {; HUE LIGHTS / PEOPLE / OH OH OOOOHHHH
                         :on      {:on on?}
                         :dimming {:brightness (:bri color)}
                         :color {:xy {:x (:x color)
                                      :y (:y color)}}})

                      :else
                      (throw (IllegalArgumentException.
                               (str "Not sure what to do with light "
                                    (pr-str light)))))})
                   (vals lights))})))

(defn recall-global-scene!
  "Recalls the global scene in the given number of milliseconds."
  [client duration]
  (let [sid (:global-scene-id @(:cache client))]
    (assert sid "No global scene id!")
    (put! client (str "v2/resource/scene/" sid) {}
          {:recall {:action   "active"
                    :duration duration}})))

(defn on?
  "Is a light object on?"
  [light]
  (:on (:on light)))

(defn color?
  "Does a light object support color?"
  [light]
  (:xy (:color light)))

(defn gradient?
  "Does a light support gradients?"
  [light]
  (:gradient light))

(defrecord HueClient [address
                      user
                      ; An atom to a map where we cache some data
                      cache]
  Client
  (config [this]
    {:type    :hue
     :address address
     :user    user})

  (setup! [this]
    (ensure-global-zone! this)
    (ensure-global-scene! this)
    this)

  (teardown! [this])

  (get-lights [this]
    (let [lights (get this "v2/resource/light" {})]
      (reduce (fn [m {:keys [id on color gradient dimming metadata] :as light}]
                (let [name (util/parse-light-name (:name metadata))
                      light {:name name
                             :id id
                             :on? (:on on)}
                      light (if gradient
                              ; Gradient
                              (let [bri (:brightness dimming)
                                    points
                                    (->> (:points gradient)
                                         (mapv (fn [point]
                                                 (c/hue (:xy (:color point))
                                                        bri))))]
                                (assoc light
                                       :color nil
                                       :gradient points))
                              ; Solid color
                            (assoc light
                                   :color (c/hue (:xy color)
                                                 (:brightness dimming))))]
                  (assoc m id light)))

              {}
              lights)))

  (set-lights! [this lights]
    (let [t1 (System/nanoTime)
          ; We can only set a single universal duration, so we'll take the
          ; longest
          duration (->> lights
                        vals
                        (keep :transition-time)
                        (reduce max 0))]
      (set-global-scene! this lights)
      (recall-global-scene! this duration)
      #_(info "Applied in" (-> (System/nanoTime)
                               (- t1)
                               (/ 1e6)
                               float)
              "ms"))))

(defmethod client/client :hue
  [config]
  (assert (string? (:user config)))
  (assert (string? (:address config)))
  (HueClient. (:address config)
              (:user config)
              (atom {})))
