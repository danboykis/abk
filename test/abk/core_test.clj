(ns abk.core-test
  (:require [clojure.test :refer :all]
            [abk.core :as abk])
  (:import [clojure.lang ExceptionInfo]))

(def blueprint {:state/one {::abk/start (fn [_] (println "[start] state/one") 1)
                            ::abk/stop (fn [x] (println "[stop] state/one -> " x))}

                :state/two {::abk/start (fn [s] (println "[start] state/two -> " @s) 2)
                            ::abk/stop (fn [x] (println "[stop] state/two -> " x)) ::abk/deps [:state/one]}

                :state/three {::abk/start (fn [s] (println "[start] state/three -> " @s) 3)
                              ::abk/stop (fn [x] (println "[stop] state/three -> " x)) ::abk/deps [:state/two]}

                :state/four {::abk/start (fn [s] (println "[start] state/four -> " @s) 4)
                             ::abk/stop (fn [x] (println "[stop] state/four -> " x))}})

(defn test-sorted [g sorted]
  (println sorted)
  (loop [[head & tail] sorted]
    (if (nil? head)
      ::sorted
      (if (every? #(< (.indexOf sorted head ) (.indexOf sorted %)) (-> (get g head) :abk.core/deps))
        (recur tail)
        (throw (ex-info (str "sorted: " sorted ", started: " head "\nbad sort at: " head) g))))))

(deftest start-states
  (testing "starting blueprint"
    (let [s (atom nil)]
      (is (every? (set (keys blueprint)) (keys @(abk/start! {:blueprint blueprint :state-ref s}))))
      (is (= (:state/one   @s) 1))
      (is (= (:state/two   @s) 2))
      (is (= (:state/three @s) 3))
      (is (= (:state/four  @s) 4)))))

(deftest start-one
  (testing "starting one in blueprint"
    (let [s (atom nil)
          _ (abk/start-one! {:blueprint blueprint :state :state/four :state-ref s})]
      (is (= (set (keys @s)) #{:state/four}))
      (is (= (:state/four @s) 4)))))

(deftest start-one-complex
  (testing "starting one complex in blueprint"
    (let [s (atom nil)
          _ (abk/start-one! {:blueprint blueprint :state :state/three :state-ref s})]
      (is (= (set (keys @s)) #{:state/three :state/two :state/one}))
      (is (= (:state/three @s) 3))
      (is (= (:state/two   @s) 2))
      (is (= (:state/one   @s) 1)))))

(deftest restart-state
  (testing "restart-state in blueprint"
    (let [s (atom nil)
          _ (abk/start-one! {:blueprint blueprint :state :state/three :state-ref s})]
      (is (= (set (keys @s)) #{:state/three :state/two :state/one}))
      (is (= (:state/three @s) 3))
      (abk/restart-state! {:blueprint blueprint :state :state/three :state-ref s}))))

(def blueprint2 {:state/one {::abk/start (fn [_] (println "[start] state/one") 1)
                             ::abk/stop (fn [x] (println "[stop] state/one -> " x))
                             ::abk/deps [:state/does-not-exist]}})

(deftest unreferenced-state
  (testing "fail on unreferenced dep"
    (try
      (let [s (atom {})
            _ (abk/start! {:blueprint blueprint2 :state-ref s})])
      (catch ExceptionInfo ei
        (is (= (ex-data ei) {:state/one {::abk/deps #{:state/does-not-exist}}}))))))

(def ^:private quiet {:info (constantly nil) :warn (constantly nil)})

(deftest start-one-diamond
  (testing "start-one! with diamond deps starts each state exactly once, deps first"
    (let [s      (atom nil)
          starts (atom [])
          mk     (fn [k] (fn [_] (swap! starts conj k) k))
          bp     {:state/d {::abk/start (mk :state/d)}
                  :state/b {::abk/start (mk :state/b) ::abk/deps [:state/d]}
                  :state/c {::abk/start (mk :state/c) ::abk/deps [:state/d]}
                  :state/a {::abk/start (mk :state/a) ::abk/deps [:state/b :state/c]}}]
      (abk/start-one! (merge quiet {:blueprint bp :state :state/a :state-ref s}))
      (is (= 4 (count @starts)) "each start-fn ran exactly once (no duplicate diamond starts)")
      (is (= #{:state/a :state/b :state/c :state/d} (set @starts)))
      (is (< (.indexOf @starts :state/d) (.indexOf @starts :state/b)))
      (is (< (.indexOf @starts :state/d) (.indexOf @starts :state/c)))
      (is (< (.indexOf @starts :state/b) (.indexOf @starts :state/a)))
      (is (< (.indexOf @starts :state/c) (.indexOf @starts :state/a)))
      (is (= #{:state/a :state/b :state/c :state/d} (set (keys @s)))))))

(deftest start-abort-respects-exclusions
  (testing "abort cleanup only stops states from the processed blueprint (exclusions honored)"
    (let [s       (atom nil)
          stopped (atom [])
          bp      {:state/keep {::abk/start (fn [_] 1)
                                ::abk/stop  (fn [_] (swap! stopped conj :state/keep))}
                   :state/ok   {::abk/start (fn [_] 2)
                                ::abk/stop  (fn [_] (swap! stopped conj :state/ok))}
                   :state/boom {::abk/start (fn [_] (throw (ex-info "boom" {:test true})))
                                ::abk/deps  [:state/ok]}}]
      ;; :state/keep is already running, started outside the failing start! call
      (abk/start-one! (merge quiet {:blueprint bp :state :state/keep :state-ref s}))
      (is (thrown-with-msg? ExceptionInfo #"boom"
                            (abk/start! (merge quiet {:blueprint bp :state-ref s}) :state/keep))
          "original start failure propagates")
      (is (= [:state/ok] @stopped) "cleanup stopped what this start! call started")
      (is (= #{:state/keep} (set (keys @s))) "excluded :state/keep was left running"))))

(deftest start-abort-best-effort-stop
  (testing "cleanup continues past a failing stop-fn and still rethrows the original error"
    (let [s       (atom nil)
          stopped (atom [])
          bp      {:state/a    {::abk/start (fn [_] 1)
                                ::abk/stop  (fn [_] (throw (ex-info "stop-fail" {})))}
                   :state/b    {::abk/start (fn [_] 2)
                                ::abk/stop  (fn [_] (swap! stopped conj :state/b))
                                ::abk/deps  [:state/a]}
                   :state/boom {::abk/start (fn [_] (throw (ex-info "boom" {})))
                                ::abk/deps  [:state/b]}}]
      (is (thrown-with-msg? ExceptionInfo #"boom"
                            (abk/start! (merge quiet {:blueprint bp :state-ref s}))))
      (is (= [:state/b] @stopped) "stop of :state/b still ran despite :state/a failing afterwards"))))

(deftest restart-state-order
  (testing "restart-state! stops the state and its dependents in order, then restarts them"
    (let [s      (atom nil)
          events (atom [])
          rec    (fn [tag k] (fn [_] (swap! events conj [tag k]) k))
          bp     {:state/one   {::abk/start (rec :start :state/one)
                                ::abk/stop  (fn [_] (swap! events conj [:stop :state/one]))}
                  :state/two   {::abk/start (rec :start :state/two)
                                ::abk/stop  (fn [_] (swap! events conj [:stop :state/two]))
                                ::abk/deps  [:state/one]}
                  :state/three {::abk/start (rec :start :state/three)
                                ::abk/stop  (fn [_] (swap! events conj [:stop :state/three]))
                                ::abk/deps  [:state/two]}
                  :state/four  {::abk/start (rec :start :state/four)
                                ::abk/stop  (fn [_] (swap! events conj [:stop :state/four]))}}]
      (abk/start! (merge quiet {:blueprint bp :state-ref s}))
      (reset! events [])
      (abk/restart-state! (merge quiet {:blueprint bp :state :state/one :state-ref s}))
      (is (= [[:stop :state/three] [:stop :state/two] [:stop :state/one]
              [:start :state/one] [:start :state/two] [:start :state/three]]
             @events)
          ":state/four is untouched; dependents stop before and start after :state/one")
      (is (= #{:state/one :state/two :state/three :state/four}
             (set (keys @s)))))))

