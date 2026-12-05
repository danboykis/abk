(ns abk.core
  (:require [abk.dag :as dag]
            [clojure.spec.alpha :as s]))

(s/def ::blueprint (s/map-of keyword? ::state))
(s/def ::state (s/keys :req [::start] :opt [::stop ::deps ::rw]))
(s/def ::start ifn?)
(s/def ::stop  ifn?)
(s/def ::rw    boolean?)
(s/def ::deps  (s/and (s/or :explicit-deps (s/coll-of keyword? :into #{})
                            :implicit-deps #(= ::everything %))
                      (s/conformer second)))

(deftype ROView [ref]
  clojure.lang.IDeref
  (deref [_] @ref))

(defn ^:private apply-exclusions [blueprint exclusions]
  (let [bp (apply dissoc blueprint exclusions)]
    (into bp (map (fn [[k {::keys [deps] :as v}]]
                    (if (empty? deps)
                      [k v]
                      [k (assoc v ::deps (apply disj deps exclusions))]))) bp)))

(defn validate [blueprint]
  (let [bp (s/conform ::blueprint blueprint)]
    (if (= ::s/invalid bp)
      (throw (ex-info "bad blueprint" (s/explain-data ::blueprint blueprint)))
      bp)))

(defn ^:private expand-deps [m everything]
  (into (empty m) (map (fn [[k {::keys [deps] :as v}]]
                         [k (if (= everything deps)
                              (assoc v ::deps (disj (set (keys m)) k))
                              v)]))
        m))

(defn check-consistency [blueprint]
  (let [deps (set (keys blueprint))]
    (reduce-kv (fn [accum k v]
                 (if-some [dangling-dep (first (drop-while deps (::deps v)))]
                   (throw (ex-info (str "unreferenced dep: " dangling-dep) {k (select-keys v [::deps])}))
                   (assoc accum k v)))
               (empty blueprint)
               blueprint)))

(defn process-blueprint [blueprint exclusions]
  (-> blueprint
      validate
      (expand-deps ::everything)
      check-consistency
      (apply-exclusions exclusions)))

(defn ^:private start-state! [{:keys [state-ref state-ro blueprint info warn] :or {info println warn println}} o]
  (info "start issued: " o)
  (when (contains? blueprint o)
    (when-let [start-fn! (get-in blueprint [o ::start])]
      (try
        (let [started-state (start-fn! (if (get-in blueprint [o ::rw]) state-ref state-ro))]
          (info "started: " o)
          (swap! state-ref assoc o started-state))
        (catch Exception ex
          (warn ex (str "Failed to start: " o))
          (throw ex))))))

(declare stop-all!)

(defn start! [{:keys [state-ref blueprint info warn] :or {info println
                                                          warn println}
               :as m}
              & exclusions]
  {:pre [(some? state-ref) (some? blueprint)]}
  (let [state-ro    (ROView. state-ref)
        blueprint   (process-blueprint blueprint exclusions)
        start-order (reverse (dag/topo-sort blueprint))]
    (try
      (doseq [o start-order]
        (start-state! (assoc m :blueprint blueprint :state-ro state-ro) o))
      (catch Exception e
        (warn "aborting start sequence..." e)
        (stop-all! m blueprint)
        (throw e)))
    state-ro))

(defn ^:private stop-state! [{:keys [state-ref blueprint info warn] :or {info println warn println}} o]
  (let [s @state-ref]
    (info "stop issued for: " o)
    (when (and (contains? blueprint o) (contains? s o))
      (if-let [stop-fn! (get-in blueprint [o ::stop])]
        (try
          (stop-fn! (get s o))
          (info "stopped: " o)
          (swap! state-ref dissoc o)
          (catch Exception ex
            (warn ex (str "Failed to stop: " o))
            (throw ex)))
        (swap! state-ref dissoc o)))))

(defn ^:private stop-all!
  "Best-effort stop of every started state in an already-processed blueprint."
  [{:keys [info warn] :or {info println warn println} :as m} processed-blueprint]
  (let [m' (assoc m :blueprint processed-blueprint)]
    (doseq [o (dag/topo-sort processed-blueprint)]
      (try
        (stop-state! m' o)
        (catch Exception ex
          (warn ex (str "Failed to stop during cleanup: " o " (continuing)")))))))

(defn stop! [{:keys [blueprint info warn] :or {info println
                                               warn println}
              :as m}
             & exclusions]
  {:pre [(some? blueprint)]}
  (let [blueprint  (process-blueprint blueprint exclusions)
        stop-order (dag/topo-sort blueprint)]
    (doseq [o stop-order]
      (stop-state! (assoc m :blueprint blueprint) o))))

(defn- reachable-set
  [neighbors state]
  (loop [worklist (vec (neighbors state))
         visited  #{}]
    (if-let [s (peek worklist)]
      (if (contains? visited s)
        (recur (pop worklist) visited)
        (recur (into (pop worklist) (neighbors s)) (conj visited s)))
      visited)))

(defn- transitive-deps
  "Set of all states `state` transitively depends on."
  [blueprint state]
  (reachable-set #(get-in blueprint [% ::deps]) state))

(defn- transitive-dependents
  "Set of all states that transitively depend on `state`."
  [blueprint state]
  (let [dependents-of (reduce-kv (fn [acc k v]
                                   (reduce (fn [a d] (update a d (fnil conj #{}) k))
                                           acc
                                           (::deps v)))
                                 {}
                                 blueprint)]
    (reachable-set dependents-of state)))

(defn start-one! [{:keys [blueprint state state-ref info warn] :or {info println warn println} :as m}]
  {:pre [(some? blueprint) (some? state) (some? state-ref)]}
  (let [state-ro    (ROView. state-ref)
        blueprint   (process-blueprint blueprint #{})
        needed      (conj (transitive-deps blueprint state) state)
        start-order (filter needed (reverse (dag/topo-sort blueprint)))]
    (doseq [dep start-order]
      (start-state! (assoc m :blueprint blueprint :state-ro state-ro) dep))
    state-ro))

(defn restart-state! [{:keys [blueprint state state-ref info warn] :or {info println
                                                                        warn println}
                       :as   m}
                      & exclusions]
  {:pre [(some? blueprint) (some? state) (some? state-ref)]}
  (let [blueprint   (process-blueprint blueprint exclusions)
        state-ro    (ROView. state-ref)
        stop-states (filterv (conj (transitive-dependents blueprint state) state)
                             (dag/topo-sort blueprint))]
    (doseq [s stop-states] (stop-state! {:state-ref state-ref :blueprint blueprint} s))
    (doseq [s (reverse stop-states)] (start-state! (assoc m :blueprint blueprint :state-ro state-ro) s))))

