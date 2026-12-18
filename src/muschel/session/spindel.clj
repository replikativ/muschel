(ns muschel.session.spindel
  "A Session on Spindel 0.2: the env and the job table live in a world's
   state, under `path`, so a fork of that world has its own copy (`cd` and
   `export` in a fork stay there).

   `world-of` returns the world to use at each call. A fixed world gives a
   standalone session; a function that selects the current fork of a larger
   context (dvergr's chat) makes one session follow that selection.

   Needs the `:spindel` alias; the rest of muschel does not depend on
   Spindel."
  (:require [muschel.env :as env]
            [muschel.session :as session]
            [org.replikativ.spindel.core :as sp]))

(defn- storable-env
  "The env without the runtime values muschel attaches on each command
   (filesystem, interrupt hook, trace sink): world state holds values, and
   these are rebuilt per command anyway."
  [env]
  (dissoc env :fs :interrupt-fn :trace))

(deftype SpindelSession [world-of path listeners]
  session/Session
  (-env [_] (sp/get-in-world (world-of) (conj path :env)))
  (-swap-env! [_ f]
    (let [w (world-of)
          old (sp/get-in-world w (conj path :env))
          new (get-in (sp/update-in-world! w (conj path :env) #(storable-env (f %)))
                      (conj path :env))]
      (doseq [l (vals @listeners)] (try (l old new) (catch Throwable _ nil)))
      new))
  (-fork [_]
    ;; The child session lives in a fork of the current world; whoever
    ;; forks owns it and releases it with `release-session!`.
    (SpindelSession. (constantly (sp/fork! (world-of))) path (atom {})))
  (-jobs [_] (or (sp/get-in-world (world-of) (conj path :jobs)) []))
  (-track-job! [_ job]
    (sp/update-in-world! (world-of) (conj path :jobs) (fnil conj []) job)
    job)
  (-purge-exited! [_]
    (let [w (world-of)
          before (count (sp/get-in-world w (conj path :jobs)))
          after (count (get-in (sp/update-in-world!
                                w (conj path :jobs)
                                (fn [js] (vec (remove #(some? (session/job-exit %)) js))))
                               (conj path :jobs)))]
      (- before after)))
  (-on-env-change [_ f]
    (let [k (gensym "muschel-listener-")]
      (swap! listeners assoc k f)
      (fn [] (swap! listeners dissoc k)))))

(defn spindel-session
  "A session whose state lives in a Spindel world under `path` (default
   `[:muschel/session]`). `world` is a world, or a zero-argument function
   returning the world to use at each call. The env at `path` is kept if
   one is there, else `initial-env` (default a fresh env)."
  ([world] (spindel-session world [:muschel/session] (env/new-env)))
  ([world path] (spindel-session world path (env/new-env)))
  ([world path initial-env]
   (let [world-of (if (sp/world? world) (constantly world) world)]
     (sp/update-in-world! (world-of) (conj path :env)
                          #(or % (storable-env initial-env)))
     (SpindelSession. world-of path (atom {})))))

(defn session-world
  "The world `session` uses now."
  [^SpindelSession session]
  ((.-world_of session)))

(defn release-session!
  "Release the world of a session made by `session/-fork`. A session made
   with `spindel-session` lives in its caller's world; the caller releases
   that world."
  [session]
  (sp/release-world! (session-world session)))
