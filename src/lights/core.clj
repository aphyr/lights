(ns lights.core
  (:gen-class)
  (:require [lights [color :as c]
                    [client :as client]]
            [lights.client [hue :as h]
                           [smartandgreen :as sag]]
            [clj-http.client :as http]
            [clojure [edn :as edn]
                     [pprint :refer [pprint]]]
            [clojure.java.io :as io]
            [clojure.tools.cli :as cli]
            [hickory [core :as hickory]
             [select :as hs]]
            [cheshire.core :as json]
            [clojure.core.reducers :as r]
            [clojure.tools.logging :refer [info warn error]]
            [org.httpkit.server :as http-server]
            [unilog.config :refer [start-logging!]])
  (:import (java.io PushbackReader)
           (java.nio.file CopyOption Files StandardCopyOption)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)))

(def config-file
  "Where do we squirrel away your config map?"
  ".config.edn")

(defn load-config
  "Returns config from file, or nil if there's no file yet."
  []
  (when (.exists (io/file config-file))
    (with-open [r (PushbackReader. (io/reader config-file))]
      (edn/read r))))

(defn config
  "Takes CLI options. Loads config from file, merging in options map. Validates
  config map, and returns it."
  ([]
   (config {}))
  ([opts]
   (let [c (merge (load-config) opts)
         c (cond-> c
            (not (contains? c :client))
            (assoc :client {:type :poly, :clients {}}))]
     c)))

(defn save-config!
  "Writes a config map to the config file as EDN."
  [config]
  (let [text   (with-out-str (pprint config))
        as-read (try (edn/read-string text)
                     (catch Exception _
                       ::unreadable))
        _ (when-not (= config as-read)
            (throw (ex-info "Config map didn't serialize correctly"
                            {:expected config
                             :actual as-read})))
        target (.toAbsolutePath (.toPath (io/file config-file)))
        attrs  (into-array FileAttribute
                           [(PosixFilePermissions/asFileAttribute
                              (PosixFilePermissions/fromString "rw-------"))])
        tmp    (Files/createTempFile (.getParent target) ".config-" ".edn"
                                     attrs)]
    (try
      (spit (.toFile tmp) text)
      (Files/move tmp target (into-array CopyOption
                                         [StandardCopyOption/ATOMIC_MOVE
                                          StandardCopyOption/REPLACE_EXISTING]))
      (finally (io/delete-file (.toFile tmp) true)))))

(defn add-client-to-config!
  "Adds a new client config map to the on-disk config."
  [id client-config]
  (-> (load-config)
      (assoc-in [:client :clients id] client-config)
      save-config!))

(defn teardown-and-save-client!
  "Takes a Client. Tears that client down, then saves its state to the config
  file."
  [client]
  ; We reload the config from the file here, to avoid persisting CLI options.
  (try (info "Tearing down client...")
       (client/teardown! client)
       (finally
         (info "Saving client config")
         (let [config  (config)
               config' (assoc config :client (client/config client))]
           (save-config! config')))))

(defn setup-config!
  "Takes a config map. Replaces its :client with a Client, and sets up that
  client. Returns resulting config.

  Also registers a shutdown hook for teardown-and-save-client! when the JVM
  exits."
  [config]
  (let [client (-> config :client client/client client/setup!)
        config (assoc config :client client)]
    (.addShutdownHook
      (Runtime/getRuntime)
      (Thread. ^Runnable (fn teardown []
                           (try (teardown-and-save-client! client)
                                (catch Throwable t
                                  (error t "Client teardown failed!"))
                                (finally
                                  (info "Shutting down agents")
                                  (shutdown-agents))))
               "lights client teardown"))
    config))

(defn map-kv
  "Takes a function (f [k v]) which returns [k v], and builds a new map by
  applying f to every pair."
  [f m]
  (into {} (r/map f m)))

(defn map-vals
  "Maps values in a map."
  [f m]
  (map-kv (fn [[k v]] [k (f v)]) m))

(defn clip
  "Clips a value to the 0-255 range."
  [x]
  (min 255 (max 0 x)))

(defn light->cluster-name
  "It's common to have multiple lights nearby, say in a single fixture. For
  now, we're going to group lights by their name up to but not including the
  final element.

  This function takes a light map like `{:name [1 2 3]}` and returns `[1 2]`.
  If the name has only one element, that's the cluster."
  [{:keys [name] :as light}]
  (assert (vector? name)
          (str "Expected a light, got " (pr-str light)))
  (if (< 1 (count name))
    (subvec name 0 (dec (count name)))
    name))

(defn lights->clusters
  "Groups a sequence of lights together into clusters. Takes a lights map,
  returns a vector of vectors of lights in the same cluster."
  [lights]
  (->> (vals lights)
       (group-by light->cluster-name)
       vals))

(defn symmetric-cluster?
  "Is a cluster of lights symmetric? That is, does it have a left and a right
  side? We like to give these lights similar colors."
  [lights]
  (->> lights
       (map :name)
       (map last)
       (every? (partial re-find #"(Left|Right)$"))
       boolean))

(defn large-cluster?
  "For large clusters (3+ lights), we introduce more variation."
  [lights]
  (<= 3 (count lights)))

(defn rand-web-palette
  "Get a color palette from the web"
  []
  (->> (http/get "http://www.colourlovers.com/api/palettes/random")
       :body
       hickory/parse
       hickory/as-hickory
       (hs/select (hs/child (hs/tag :palettes)
                            (hs/tag :palette)
                            (hs/tag :colors)
                            (hs/tag :hex)))
       (map :content)
       (map first)
       (map c/hex)))

; Borrowed from Jepsen.util
(defn rand-exp
  "Generates a exponentially distributed random value with rate parameter
  lambda."
  [lambda]
  (* (Math/log (- 1 (rand))) (- lambda)))

(defn rand-distribution
  "Generates a random value with a distribution (default `:uniform`) of:
   ```clj
   ; Uniform distribution from min (inclusive, default 0) to max (exclusive, default Long/MAX_VALUE).
   {:distribution :uniform, :min 0, :max 1024}

   ; Geometric distribution with mean 1/p.
   {:distribution :geometric, :p 1e-3}

   ; Select a value from a sequence with equal probability.
   {:distribution :one-of, :values [-1, 4097, 1e+6]}

   ; Select a value based on weights. :weights are {value weight ...}
   {:distribution :weighted :weights {1e-3 1 1e-4 3 1e-5 1}}
   ```"
  ([] (rand-distribution {}))
  ([distribution-map]
   (let [{:keys [distribution min max p values weights]} distribution-map
         distribution (or distribution :uniform)
         min (or min 0)
         max (or max Long/MAX_VALUE)
         _   (assert (case distribution
                       :uniform   (< min max)
                       :geometric (number? p)
                       :one-of    (seq values)
                       :weighted  (and (map? weights)
                                       (->> weights
                                            vals
                                            (every? number?)))
                       false)
                     (str "Invalid distribution-map: " distribution-map))]
     (case distribution
       :uniform   (long (Math/floor (+ min (* (rand) (- max min)))))
       :geometric (long (Math/ceil  (/ (Math/log (rand))
                                       (Math/log (- 1.0 p)))))
       :one-of    (rand-nth values)
       :weighted  (let [values  (keys weights)
                        weights (reductions + (vals weights))
                        total   (last weights)
                        choices (map vector values weights)]
                    (let [choice (rand-int total)]
                      (loop [[[v w] & more] choices]
                        (if (< choice w)
                          v
                          (recur more)))))))))

(defn rand-palette
  "Generate a random color palette."
  []
  (let [; Are we broadly a monochrome, opposing, tertiary, or quaternary scheme?
        anchor-n (condp < (rand)
                   3/4  1
                   1/2  2
                   1/4  3
                        4)
        h       (rand) ; primary hue
        dh      1/24   ; noise in hue space
        ds      1/12   ; noise in saturation space
        dv      1/3    ; noise in value space
        ; Generate anchor hues widely separated around the color wheel
        anchors (map (fn [i]
                       (+ h (* i (/ anchor-n))))
                     (range anchor-n))
        ;_ (println "Raw anchors:" anchors)
        ; Often we only want, say, two of those 4 anchors. Note that we
        ; deliberately over-represent more monochrome schemes because they're
        ; more likely to be rejected during transition. To tune this
        ; distribution, try (->> (repeatedly #(l/rand-exp 1)) (map (fn [x]
        ; (long (min x 4)))) (take 10000) frequencies (into (sorted-map)))
        anchor-n (-> (rand-distribution {:distribution :geometric
                                         :p 1/2})
                     (min 4))
        anchors  (take anchor-n (shuffle anchors))]
    ;(println "Restricted anchors count" (count anchors))
    ; Now expand those anchor hues into a larger palette
    (mapcat (fn [anchor]
              (map (fn [i]
                     ; Add some noise to the anchor, producing a color
                     (c/hsv (- anchor (rand dh))
                            (- 1 (rand ds))
                            (- 1 (rand dv))))
                   ; A few colors per anchor. Mostly one, but sometimes up to
                   ; 8, which creates strong bias with sparing highlights.
                   (range (rand-distribution {:distribution :geometric
                                              :p 2/3}))))
           anchors)))

(defn perturb-color
  "Takes a color and an optional factor, and returns a nearby Hue color with a
  bit of noise."
  ([color]
   (perturb-color color 1))
  ([color factor]
   (-> color
       (c/perturb-h (* 1/16 factor))
       (c/perturb-s (* 1/12 factor))
       (c/perturb-v (* 1/6 factor)))))

(defn near-hue?
  "Are two colors nearby each other in hue space, or would transitioning
  between them bring the color uncomfortably close to white?"
  [c1 c2]
  (let [; How far are we going in hue space?
        dh (Math/abs (- (c/h c1) (c/h c2)))]
    ; (prn :c1 c1 :l (c/l c1) :v (c/v c1) :bri (-> c1 c/->hue :bri))
    (or (< dh 1/3)        ; no wrap
        (< 2/3 dh)        ; wrap
        (< (c/l c1) 1/10)    ; h1 very dim
        (< (c/l c2) 1/10)))) ; h2 very dim

(defn transition-time
  "How long should we take to apply a transition to a new state?"
  [config]
  (-> (:interval config)
      (* 1000) ; millis
      (* 3/5)  ; spend some time stable
      long))

(defn color-update
  "Takes a config map, a light map, and a color. Produces a new lights map with
  :dimming and :color transitioning to that color."
  [config light color']
  ;(prn "Color:" color')
  {(:id light)
   (assoc light
          ; An experiment--turning off lights entirely when we ask for very
          ; dim values. I'm not sure I like this--the transition is rather
          ; abrupt.
          :on? true #_(< 0 (c/l color'))
          :transition-time (transition-time config)
          ; Scale by CLI brightness
          :color (c/update-l color' * (:brightness-max config) 1/100))})

(defn apply-color-to-light
  "Applies a color to a particular light, yielding a settings map for lights!
  with a single key (:id light) to a map of values to set for that light. Or
  nil if it doesn't think it can execute this transition while preserving
  ~aesthetic~."
  [config color' light]
  ;(pprint light)
  (let [color (:color light)]
    (if (near-hue? color color')
      ; We can execute an aesthetic transition
      (color-update config light color')
      ; Try turning the light off instead.
      (do ;(prn "color" color "->" color' " too far, turning off")
          ;(color-update config light (c/assoc-l color 0))
          nil ; Abort
          ))))

(defn apply-gradient-to-light-
  "Picks a few points from a gradient and constructs a settings map for lights!
  which applies palette colors to a light as a gradient. Returns nil if we fail
  to generate a new gradient, which will happen often."
  [config palette light]
  (let [colors  (or (:gradient light)
                    [(:color light)])
        palette (shuffle palette)
        ; Get the endpoints.
        p1 (or (first colors) (first palette))
        p2 (or (peek colors)  (second palette))
        ; Find new endpoint colors
        p1 (first (filter (partial near-hue? p1) (shuffle palette)))
        p2 (first (filter (partial near-hue? p2) (shuffle palette)))
        ; We won't scale luminosity; strips are generally dim relative to all
        ; other lights
        luminosity (rand)]
    (when (and p1 p2)
      (let [; Perturb and pin to max values
            ; Pin to max value
            p1 (-> p1 perturb-color (c/assoc-v 1))
            p2 (-> p2 perturb-color (c/assoc-v 1))
            ; Build a five-point gradient between these two, rotating through
            ; hue space. Start by computing a hue angle...
            h1 (c/h p1)
            h2 (c/h p2)
            dh (- h2 h1)
            ; We can go either direction in hue space, but prefer a smaller
            ; angle more often--it stops us from getting locked into rainbow
            ; schemes and lets us do more monochromes
            [dh1 dh2] (sort-by abs [dh (- 1 dh)])
            dh (if (< (rand) 4/5)
                 dh1
                 dh2)
            ; Number of points
            n 5
            dh (/ dh n)
            ; Interpolate linearly through saturation space
            ds (/ (- (c/s p2) (c/s p1)) n)
            ; Expand to 5 color points
            colors' (mapv (fn [i]
                            (-> (c/hsl (+ h1       (* i dh))
                                       (+ (c/s p1) (* i ds))
                                       luminosity) ; Always max luminosity
                                c/->hue))
                          (range n))]
        ; Double-check that our newly generated midpoint won't pull us too far
        ; from the current midpoint.
        (if (or (< (count colors) 3)
                  (near-hue? (nth colors 2) (nth colors' 2)))
          {(:id light)
           (assoc light
            :transition-time  (transition-time config)
            :gradient         colors')}
          ;(prn "New gradient midpoint too far from current midpoint")
          )))))

(defn apply-gradient-to-light
  "Like apply-gradient-to-light-, but retries several times in hopes of getting
  a working transition."
  [config palette light]
  (loop [tries 10]
    (when (pos? tries)
      (or (apply-gradient-to-light- config palette light)
          (recur (dec tries))))))

(defn apply-palette-to-light
  "Applies a palette, possibly with a preferred color, to a light, returning an
  update map or nil."
  [config palette color light]
  (if (client/gradient? light)
    (apply-gradient-to-light config palette light)
    (apply-color-to-light config color light)))

(defn merge-settings
  "Merges several individual settings maps. If any are nil, returns nil; this
  represents a failure to satisfy aesthetic requirements."
  [settings]
  (when (every? identity settings)
    (reduce merge {} settings)))

(defn apply-palette-to-cluster
  "Applies a palette to a specific cluster, yielding a settings map for
  lights! Or nil if it can't find a way to do that aesthetically."
  [config palette cluster]
  (let [cluster-name (light->cluster-name (first cluster))
        cluster-settings (-> config :clusters (get cluster-name))
        cluster-brightness (:brightness cluster-settings 1)
        monochrome? (if (large-cluster? cluster)
                      ; For large clusters, we can do everything as one color,
                      ; or break it up.
                      (rand-nth [true false])
                      ; For small clusters, we always do monochrome.
                      true)
        ; Dims a color so it's (on average) multiplied by the cluster
        ; brightness factor.
        scale-brightness (if (< cluster-brightness 1)
                           (fn scale-brightness [color]
                             (c/update-v color * (rand-exp cluster-brightness)))
                           ; A little bit of a hack; we use an exponental
                           ; distribution for scaling normally, which gives
                           ; nice results aesthetically (lots of lights dim,
                           ; occasionally a full-bright) but can turn a small
                           ; cluster almost entirely off. We'll only apply this
                           ; when users explicitly ask us to scale down a
                           ; cluster.
                           identity)]
    (if monochrome?
      ; Try to find a single color that works
      (loop [colors (shuffle palette)]
        (when (seq colors)
          (let [[color & colors] colors
                settings
                (merge-settings
                  (cond
                    ; If we're dealing with a symmetric cluster, give them the
                    ; same color.
                    (symmetric-cluster? cluster)
                    (map (partial apply-palette-to-light config palette
                                  (scale-brightness color))
                         cluster)

                    ; Otherwise, introduce some random noise
                    true
                    (map (partial apply-palette-to-light config palette)
                         (map (comp perturb-color scale-brightness)
                              (repeat color))
                         cluster)))]
            (or settings
                ; Didn't work, try another color
                (recur colors)))))
      ; Break the cluster up into individual lights and try them separately
      (->> cluster
           (map vector)
           (map (partial apply-palette-to-cluster config palette))
           merge-settings))))

(defn apply-palette!
  "Takes a config map, the current state of the lights, and a palette. Applies
  palette to lights over dt seconds. Each cluster gets the same state plus a
  little noise. Avoids taking lights through low-saturation colors by ensuring
  their hues are close-ish, or by turning them off. Returns nil and does
  nothing if it can't preserve aesthetic transitions."
  ([config palette]
   (apply-palette! config (client/get-lights (:client config)) palette))
  ([config lights palette]
   (let [clusters (lights->clusters lights)
         settings (map (partial apply-palette-to-cluster config palette)
                       clusters)]
     (if (some nil? settings)
       (do ;(println "Skipping palette; can't transform aesthetically")
           (print ".")
           (flush)
           nil)
       (do (client/set-lights! (:client config) (reduce merge {} settings))
           (print "O")
           (flush)
           true)))))

(defn apply-rand-palette!
  "Applies a random palette to the current light state, retrying until it can
  generate a palette which can be applied aesthetically."
  [config]
  (let [lights (client/get-lights (:client config))]
    ;(prn "lights:")
    ;(pprint lights)
    (loop []
      (or (apply-palette! config lights (rand-palette))
          (recur)))))

(defn once!
  "Takes a config map and applies a new random palette, just once."
  [config]
  (apply-rand-palette! config))

(defn party!
  "Takes a config map and continuously adjusts the lights to random palettes
  every interval seconds."
  [config]
  (let [palette' (rand-palette)]
    (try (apply-rand-palette! config)
         (Thread/sleep (* 1000 (:interval config)))
         (catch java.io.EOFException e
           (warn e "EOF, retrying")
           (Thread/sleep 1000)))
    (recur config)))

(defn serve!
  "Runs a little web server, so other things (e.g. home-assistant) can ask for
  the lights to change. Right now this just responds to any GET request to /."
  [config]
  (http-server/run-server
    (fn handle [req]
      (do (once! config)
          {:status 200
           :headers {"Content-Type" "application/json"}
           :body    "true"}))
    {:port 8946})
  (info "Listening on port 8946")
  (info "Try: curl http://localhost:8946/")
  (while true (Thread/sleep 10000)))

(def cli-opts
  "tools.cli argument parsing spec"
  [
   ["-i" "--interval SECONDS" "Number of seconds between transitions."
    :default  60
    :parse-fn parse-long
    :validate [pos? "Must be positive"]]

   ["-a" "--address ADDRESS" "IP address or DNS name of your Hue bridge."]

   ["-b" "--brightness-max PERCENT" "Maximum brightness (of standard lamps). 0-100."
    :default 100
    :parse-fn parse-long
    :validate [#(<= 0 % 100) "Must be between 0 and 100"]]

   ["-u" "--user USERNAME" "Username for your Hue bridge."]
  ])

(defn off!
  "Turns all lights off."
  [{:keys [client] :as config}]
  (->> (client/get-lights client)
       (mapv (fn [[id light]]
               [id (assoc light
                          :transition-time 1000
                          :on? false)]))
       (into {})
       (client/set-lights! client)))

(defn -main
  "Main entry point"
  ([]
   (println "Usage: lein run <cmd> <flags ...>")
   (println)
   (println "Commands:")
   (println "  discover     Lists available client devices")
   (println "  pair-hue     Pairs a Hue bridge")
   (println "  pair-sag     Pairs Smart and Green lights")
   (println "  clusters     Lists available clusters of lights")
   (println "  once         Changes the light colors once only.")
   (println "  party        Changes the light colors repeatedly.")
   (println "  off          Turns all lights off.")
   (println "  serve        Runs a little HTTP RPC server")
   (println)
   (println "Flags:")
   (println (:summary (cli/parse-opts [] cli-opts))))
  ([cmd & args]
   ; Suppress dbus logging; it's overly chatty
   (start-logging! {:level     "info"
                    :console   true
                    :overrides {"org.freedesktop.dbus" "warn"}})
   (try
     (let [{:keys [options arguments summary errors]}
           (cli/parse-opts args cli-opts)]
       (when errors
         (doseq [e errors]
           (println "Error: " e))
         (System/exit 1))

       (case cmd
         "discover"
         (let [config (config options)]
           (h/discover-cmd)
           (println)
           (sag/discover-cmd (:sag (:clients (:client config)))))

         "pair-hue"
         (let [client-config (h/pair-cmd! (:address options))]
           (add-client-to-config! :hue client-config))

         "pair-sag"
         (let [config        (config options)
               client-config (sag/pair-cmd! (:sag (:clients (:client config))))]
           (add-client-to-config! :sag client-config))

         "clusters"
         (->> options
              config
              setup-config!
              :client
              client/get-lights
              lights->clusters
              (map (comp light->cluster-name first))
              sort
              (mapv println))

         "once"
         (once! (setup-config! (config options)))

         "party"
         (party! (setup-config! (config options)))

         "off"
         (off! (setup-config! (config options)))

         "serve"
         (serve! (setup-config! (config options))))

       (System/exit 0))
     (catch clojure.lang.ExceptionInfo e
       (error e "Egads! A fatal error!\n"
              (with-out-str
                (pprint (ex-data e))))
       (System/exit 1))
     (catch Throwable t
       (error t "Egads! A fatal error!")
       (System/exit 1)))))
