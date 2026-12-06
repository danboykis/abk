# abk

In honor of A.B. Kahn the inventor of [Kahn's algorithm](https://en.wikipedia.org/wiki/Topological_sorting#Kahn.27s_algorithm).

This little library manages state in an opinionated way, by storing all of it as a map in a clojure atom.
That's right, we put all the mutable state in one globally accessible atom. It's great.

## Install

deps.edn:

```clojure
com.danboykis/abk {:mvn/version "0.1.3"}
```

project.clj:

```clojure
[com.danboykis/abk "0.1.3"]
```

## Usage

abk starts (and stops) *states* described by a **blueprint**: a plain map of
keyword -> state descriptor. All started values live in one atom that you own.

```clojure
(require '[abk.core :as abk])
```

### Define a blueprint

Each state descriptor supports:

| key           | required | description                                                                 |
|---------------|----------|-----------------------------------------------------------------------------|
| `::abk/start` | yes      | 1-arg fn, receives the state atom, returns the started value                |
| `::abk/stop`  | no       | 1-arg fn, receives the started value, performs cleanup                      |
| `::abk/deps`  | no       | keywords this state depends on, or `::abk/everything`                       |
| `::abk/rw`    | no       | if true, start fn gets the raw (read-write) atom, default is read-only view |

```clojure
(def blueprint
  {:app/config {::abk/start (fn [_]
                              (println "loading config")
                              {:port 8080})}

   :app/db     {::abk/start (fn [s]
                              ;; start fns receive a read-only view of the
                              ;; state atom, deref it to see started deps
                              (let [cfg (:app/config @s)]
                                (println "connecting on" (:port cfg))
                                {:conn :database}))
                ::abk/stop  (fn [conn] (println "closing" conn))
                ::abk/deps  [:app/config]}

   :app/server {::abk/start (fn [s]
                              (let [{:keys [conn]} (:app/db @s)]
                                (println "serving with" conn)
                                {:server :jetty}))
                ::abk/stop  (fn [_] (println "stopping server"))
                ::abk/deps  [:app/db]}})
```

### Start everything

`abk/start!` walks the blueprint in dependency order (Kahn's algorithm),
starting each state and assoc'ing its value into your atom. It returns a
read-only (deref-only) view of the atom.

```clojure
(def state (atom nil))

(def state-ro (abk/start! {:blueprint blueprint :state-ref state}))

@state-ro
;; => {:app/config {:port 8080}
;;     :app/db     {:conn :database}
;;     :app/server {:server :jetty}}
```

If any start fn throws, abk stops whatever it had already started (best
effort) and rethrows the original exception.

### Stop everything

`abk/stop!` stops states in reverse dependency order, calling each
`::abk/stop` fn with the started value and dissoc'ing it from the atom.

```clojure
(abk/stop! {:blueprint blueprint :state-ref state})

@state ;; => {}
```

### Excluding states

Both `start!` and `stop!` take varargs of states to exclude — handy when a
state is managed elsewhere (e.g. already running in a REPL):

```clojure
(abk/start! {:blueprint blueprint :state-ref state} :app/db)
;; starts :app/config and :app/server only
```

### Start just one state

`abk/start-one!` starts a single state plus its transitive dependencies —
nothing else:

```clojure
(abk/start-one! {:blueprint blueprint :state :app/db :state-ref state})

(set (keys @state)) ;; => #{:app/config :app/db}
```

### Restart a state

`abk/restart-state!` stops a state *and everything that transitively depends
on it*, then starts them all again in order:

```clojure
(abk/restart-state! {:blueprint blueprint :state :app/config :state-ref state})
;; stops :app/server, :app/db, :app/config — then starts them back up
```

### Depending on everything

Use `::abk/everything` as the deps of a state that must start last (e.g. a
router that needs every other component):

```clojure
{:app/routes {::abk/start (fn [s] (make-routes @s))
              ::abk/deps  ::abk/everything}}
```

### Read-write access

By default start fns get a deref-only view of the atom. If a state genuinely
needs to mutate the atom itself (e.g. a background job reporting progress),
opt in with `::abk/rw`:

```clojure
{:app/worker {::abk/start (fn [s] (future (swap! s assoc :app/progress 0)))
              ::abk/rw    true}}
```

### Custom logging

`start!`, `stop!`, `start-one!` and `restart-state!` accept optional `:info`
and `:warn` fns (default `println`):

```clojure
(abk/start! {:blueprint blueprint
             :state-ref state
             :info      (fn [& args] (apply println "[abk]" args))
             :warn      (constantly nil)}) ; silence warnings
```

## License

http://unlicense.org/
