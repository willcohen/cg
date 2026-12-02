;; Copyright (c) 2026 Will Cohen
;;
;; Part of cg, under the Apache License v2.0 with LLVM Exceptions.
;; See LICENSE for license information.
;; SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

(ns cg-app.backend.api
  "API handlers for the CG backend. A run gives a summary and the GeoJSON of
   its map-layer and dataset results (see wire-result). A client gets the
   rows of one dataset through /api/data/:var."
  (:require [babashka.nrepl.impl.server :as nrepl-impl]
            [babashka.nrepl.server.middleware :as nrepl-mw]
            [cg.run :as run]
            [cg.geo :as geo]
            [cg.dsl :as dsl]
            [cg.dataset :as ds]
            [cg.metadata :as metadata]
            [cg.feature :as feature]
            [cg.trace :as trace]
            [sci.core :as sci]
            [sci.lang]
            [charred.api :as charred]
            [clojure.core.async :as async]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.logging :as log]
            [clojure.walk :as walk]
            [ring.core.protocols :as protocols]))

(set! *warn-on-reflection* true)

(defonce sessions (atom {}))

(def cg-project-root
  "Root of the CG core project. session-input reads a relative path here when
   the root of the session does not have it."
  (let [cwd (System/getProperty "user.dir")
        parent (.getParent (java.io.File. ^String cwd))]
    (cond
      (.endsWith cwd "cg-app") (str parent "/cg")
      (.endsWith cwd "cg") cwd
      (.exists (java.io.File. ^String (str cwd "/cg"))) (str cwd "/cg")
      :else cwd)))

(def ^:private builtin-ns-prefixes
  "Prefixes of the namespaces whose vars are not user vars. cg.session holds
   the results of the last run."
  (into ["clojure." "sci." "nrepl." "cg.session"]
        (map str (keys dsl/cg-namespaces))))

(def ^:private session-ttl-ms
  "Sessions expire after 30 minutes of inactivity. A session stays while a
   client of its REPL is connected (see expire-sessions!)."
  (* 30 60 1000))

(defn- now-ms [] (System/currentTimeMillis))

(defn- swap-session!
  "(apply f session args) for the session `sid` when it exists, so that a
   session that went does not come back. Gives the sessions."
  [sid f & args]
  (swap! sessions #(cond-> % (contains? % sid) (update sid (fn [s] (apply f s args))))))

(defn- file-under
  "The absolute path of `path` under the directory `dir` when that file
   exists, else nil."
  [dir path]
  (when dir
    (let [f (java.io.File. ^String dir ^String path)]
      (when (.exists f)
        (.getAbsolutePath f)))))

(defn- session-input
  "What the session `sid` reads for `path`: an absolute path as it is, else the
   file under the :root of the session, else the file under the CG project
   root, else the classpath resource of the library as cg.run/module-text
   finds it, else `path`."
  [sid path]
  (let [f (java.io.File. ^String path)]
    (if (.isAbsolute f)
      path
      ;; The root is read at each call, because a later request can change it.
      (or (file-under (get-in @sessions [sid :root]) path)
          (file-under cg-project-root path)
          (when-not (.exists f)
            (io/resource (str/replace-first path #"^src/" "")))
          path))))

(defn- set-session-root!
  "The last root wins, so a later REPL eval resolves paths like the last run."
  [sid root]
  (when root
    (swap-session! sid assoc :root root)))

(defn- sci-out-printer
  "`f` with *out* bound to sci/out when sci/out holds a Writer: an nREPL eval
   binds it to its client, and with-out-str to its buffer. Else `f` prints to
   *out*: in a load, in a run and on the threads of its flow. The cg context
   prints with the JVM fns, which write to *out*."
  [f]
  (fn [& xs]
    (let [w @sci/out]
      (if (instance? java.io.Writer w)
        (binding [*out* w] (apply f xs))
        (apply f xs)))))

(defn- new-session
  "Creates the session `sid` with its own SCI context. Overrides load-module
   and slurp to read paths as session-input does, and the print fns to print
   to sci/out when it holds a Writer (see sci-out-printer)."
  [sid]
  (let [ctx (dsl/create-cg-context)
        env (:env ctx)
        ;; path -> content hash. Record the path before the eval, or two
        ;; modules that load each other recurse to a StackOverflowError.
        ;; Remove a module that throws, because the next load must try again.
        loaded (atom {})]
    (swap! env assoc-in [:namespaces 'cg.run 'load-module]
           (fn [path]
             (let [input (session-input sid path)
                   resolved (str input)
                   content (slurp input)
                   h (hash content)]
               (when-not (= h (get @loaded resolved))
                 (swap! loaded assoc resolved h)
                 (try
                   (run/eval-cg* ctx content)
                   (catch Throwable e
                     (swap! loaded dissoc resolved)
                     (throw e))))
               {:path resolved})))
    (swap! env assoc-in [:namespaces 'clojure.core 'slurp]
           (fn [path & opts]
             (apply slurp (session-input sid path) opts)))
    (swap! env update-in [:namespaces 'clojure.core] merge
           (update-vals {'println println 'print print 'prn prn 'pr pr
                         'printf printf 'newline newline 'flush flush}
                        sci-out-printer))
    {:sci-ctx ctx
     :last-access (now-ms)}))

(defn- touch-session!
  [sid]
  (swap-session! sid assoc :last-access (now-ms)))

(defn- repl-connected? [sess]
  (boolean (some-> (get-in sess [:repl :clients]) deref seq)))

(defn- stop-repl!
  "Closes the nREPL server of the session `sess` and its client connections."
  [sess]
  (when-let [{:keys [^java.net.ServerSocket socket clients]} (:repl sess)]
    (.close socket)
    (run! #(.close ^java.net.Socket %) @clients)))

(declare executions)

(defn- running-sids
  "The ids of the sessions that have a running execution. A run updates no
   :last-access, and a run can take longer than the session TTL."
  []
  (into #{} (keep (fn [e] (when (= :running (:status e)) (:sid e)))) (vals @executions)))

(defn- expire-sessions!
  []
  (let [cutoff (- (now-ms) session-ttl-ms)
        running (running-sids)
        [old new] (swap-vals! sessions
                              (fn [m]
                                (into {} (filter (fn [[sid s]] (or (repl-connected? s)
                                                                   (contains? running sid)
                                                                   (> (:last-access s) cutoff)))
                                                 m))))]
    (run! stop-repl! (vals (apply dissoc old (keys new))))))

(defn- get-session-id [request]
  (get-in request [:headers "x-session-id"]))

(defn- get-session! [request]
  (expire-sessions!)
  (let [sid (get-session-id request)]
    (when-not sid
      (throw (ex-info "Missing session ID" {:status 400})))
    (let [sess (get @sessions sid)]
      (when-not sess
        (throw (ex-info "Session not found or expired" {:status 404})))
      (touch-session! sid)
      sess)))

(defn- get-dataset-crs [dataset]
  (or (:crs (meta dataset))
      (when-let [first-row (first (ds/rows dataset :as-maps))]
        (when-let [geom (:geometry first-row)]
          (feature/get-crs geom)))))

(defn- crs-4326?
  "True if `crs-str` names EPSG:4326 or OGC:CRS84. For PROJJSON, only the
   top-level id counts, because a projected CRS embeds its 4326 base_crs."
  [crs-str]
  (boolean
   (when (string? crs-str)
     (let [s (str/trim crs-str)]
       (if (str/starts-with? s "{")
         (let [id   (get (charred/read-json s) "id")
               code (get id "code")]
           (or (and (= "EPSG" (get id "authority")) (contains? #{4326 "4326"} code))
               (and (= "OGC" (get id "authority")) (= "CRS84" code))))
         (or (re-find #"(?i)4326" s) (re-find #"(?i)CRS84" s)))))))

(defn- introspect-var [var-name val]
  (if (ds/dataset? val)
    {:name var-name
     :type "dataset"
     :row-count (ds/row-count val)
     :crs (get-dataset-crs val)}
    {:name var-name
     :type (cond
             (fn? val) "function"
             (number? val) "number"
             (string? val) "string"
             (map? val) "map"
             (sequential? val) "collection"
             :else (.getName (class val)))}))

(defn- dataset-crs-str
  "The CRS of `dataset` as a string, EPSG:4326 when it has none. The crs
   member of a GeoJSON file gives its name or its EPSG code, else nil."
  [dataset]
  (let [crs (get-dataset-crs dataset)]
    (cond
      (string? crs) crs
      (:properties crs) (let [{:keys [name code]} (:properties crs)]
                          (or name (some->> code (str "EPSG:"))))
      (map? crs) (charred/write-json-str crs)
      :else "EPSG:4326")))

(defn- dataset-in-4326
  "`dataset` with each geometry in EPSG:4326, from the CRS `crs-str`. With no
   `crs-str`, the rows go out as they are."
  [dataset crs-str]
  (if (or (nil? crs-str) (crs-4326? crs-str))
    dataset
    (ds/->dataset (mapv (fn [row]
                          (if-let [geom (:geometry row)]
                            (assoc row :geometry (geo/transform-geom geom crs-str "EPSG:4326"))
                            row))
                        (ds/rows dataset :as-maps)))))

(defn- builtin-ns? [ns-str]
  (some #(.startsWith ^String ns-str %) builtin-ns-prefixes))

(defn- user-vars
  "The user-defined vars of an SCI context, each as an introspect-var map with
   :ns and :qualified."
  [sci-ctx]
  (let [env (:env sci-ctx)
        namespaces (get @env :namespaces)]
    (->> namespaces
         (mapcat (fn [[ns-sym ns-map]]
                   (when (and (symbol? ns-sym)
                              (not (builtin-ns? (str ns-sym))))
                     (->> ns-map
                          (filter (fn [[k _]]
                                    (and (symbol? k)
                                         (not (#{:obj :aliases :refers :imports :refer-clojure} k))
                                         (not= k 'require))))
                          (keep (fn [[k v]]
                                  (let [val (if (instance? sci.lang.Var v) @v v)]
                                    (when-not (or (= val :sci.impl.vars/unrealized)
                                                  (nil? val))
                                      (assoc (introspect-var (str k) val)
                                             :ns (str ns-sym)
                                             :qualified (str ns-sym "/" k))))))))))
         (into []))))

(defn- lookup-var-value [sci-ctx var-name]
  (let [env @(:env sci-ctx)
        deref-var (fn [v] (if (instance? sci.lang.Var v) @v v))]
    (or (when-let [v (get-in env [:namespaces 'user (symbol var-name)])]
          (deref-var v))
        (when-let [[_ ns-str name-str] (re-matches #"(.+)/(.+)" var-name)]
          (when-let [v (get-in env [:namespaces (symbol ns-str) (symbol name-str)])]
            (deref-var v)))
        ;; A module file opened as the session entry defines its vars in its
        ;; own namespace, but the client fetches by the unqualified name from
        ;; /api/session/vars.
        (some (fn [[ns-sym ns-map]]
                (when (and (symbol? ns-sym) (not (builtin-ns? (str ns-sym))))
                  (when-let [v (get ns-map (symbol var-name))]
                    (deref-var v))))
              (get env :namespaces)))))

(defn health [_request]
  {:status 200
   :body {:status "ok"}})

(defn- result-count [results]
  (cond
    (ds/dataset? results) (ds/row-count results)
    (sequential? results) (count results)
    (some? results) 1
    :else 0))

(defn- layer-sink
  "The map-layer result in `r`: `r` itself, as a table-> run gives it, or the
   one item of a vector, as sink-step collects it, else nil."
  [r]
  (let [sink? (fn [x] (and (map? x) (:layer x)))]
    (cond
      (sink? r) r
      (and (vector? r) (= 1 (count r)) (sink? (first r))) (first r))))

(defn- report-shaped?
  "True for the report shapes of cg-gui.run.js/report-shaped?: summarize
   tallies, one tally map, a block-presence result, or a report table."
  [r]
  (boolean
   (or (and (map? r) (or (:cells r)
                         (and (:counts r) (:rows r))
                         (and (:columns r) (:rows r))))
       (and (sequential? r) (map? (first r)) (:cells (first r))))))

(defn- without-geometry
  "`x` with each map entry whose value is a geometry dropped, at any depth,
   because a report must not depend on a geometry."
  [x]
  (walk/postwalk (fn [v]
                   (if (map? v)
                     (into (empty v) (remove (fn [[_ e]] (feature/is-geometry? e))) v)
                     v))
                 x))

(defn- report-wire
  "A report-shaped result as {:title :columns :rows}, which the hosts draw
   with no cg module."
  [r]
  (if (and (map? r) (:columns r) (:rows r))
    r
    (ds/report-table r nil)))

(defn- wire-result
  "A run result as JSON data for the hosts. A map-layer result stays as it
   is. A dataset becomes a plain map-layer in EPSG:4326. A report becomes a
   report-table, {:title :columns :rows}. A number, a string or a boolean stays
   as it is, as the JS run gives it. Any other result gives nil, because it can
   hold a JTS geometry, and JSON cannot."
  [model r]
  (cond
    (layer-sink r) r
    (ds/dataset? r) (ds/map-layer (dataset-in-4326 r (dataset-crs-str r)) {:name model})
    (report-shaped? r) (report-wire (without-geometry r))
    (or (number? r) (string? r) (boolean? r)) r
    :else nil))

(defn- kept-value
  "The value that a session keeps of a run result: the dataset that went into
   map-layer, else the result."
  [r]
  (or (some-> (layer-sink r) meta :dataset) r))

(defn- keep-results!
  "Interns cg.session/results in `ctx`: model name -> kept-value, for the
   model of the run and each map-layer model that did not fail."
  [ctx {:keys [model result layers]}]
  (sci/intern ctx (sci/create-ns 'cg.session) 'results
              (into {model (kept-value result)}
                    (keep (fn [l] (when-not (contains? l :error)
                                    [(:model l) (kept-value (:result l))])))
                    layers)))

(defn- run-in-session
  "Gives {:count :name :results :layers}, the shape that the map hosts read."
  [sess body]
  (let [ctx (:sci-ctx sess)
        file (some-> (:filename body) (str/split #"[/\\]") last)
        opts (assoc (:opts body) :map-layers true :file file)
        {:keys [model result layers] :as out}
        (binding [run/*cg-context* ctx
                  run/*session-file* file]
          (run/run-file (:code (metadata/split-code-and-metadata (:code body))) opts))]
    (keep-results! ctx out)
    {:count (result-count result)
     :name model
     :results (wire-result model result)
     :layers (mapv (fn [l] (if (contains? l :error)
                             l
                             {:model (:model l) :result (wire-result (:model l) (:result l))}))
                   layers)}))

(defonce executions
  ;; id -> {:id :chan :status (:running, :complete or :failed) :result
  ;;        :ended-at}. Public, because tests seed a live entry for the 409 path.
  (atom {}))

(def ^:private execution-ttl-ms
  "Finished executions and their results expire after 30 minutes."
  (* 30 60 1000))

(defn- prune-executions! []
  (let [cutoff (- (now-ms) execution-ttl-ms)]
    (swap! executions
           (fn [m]
             (into {} (remove (fn [[_ e]]
                                (and (not= :running (:status e))
                                     (< (:ended-at e 0) cutoff)))
                              m))))))

(defn- live-execution [m]
  (some #(when (= :running (:status %)) %) (vals m)))

(defn- finish-execution!
  "The sleep before the untap lets in-flight events arrive."
  [id updates sentinel]
  (let [{:keys [chan sid]} (get @executions id)]
    (swap! executions update id merge updates {:ended-at (now-ms)})
    ;; The TTL of the session starts again when its run ends.
    (when sid (touch-session! sid))
    (Thread/sleep 100)
    (trace/untap-trace chan)
    (async/put! chan (merge {:kind "execution-ended" :execution-id id} sentinel))
    (async/close! chan)))

(defn- trace-writer
  "A Writer that sends each line of its text as an \"output\" trace event.
   `stream` is \"out\" or \"err\". The client of an execution reads only the
   trace. It cannot see the output of the backend process."
  ^java.io.Writer [stream]
  (let [buf (StringBuilder.)
        emit! (fn [^String text] (trace/emit! "output" {:stream stream :text text}))
        emit-lines! (fn []
                      (loop []
                        (let [i (.indexOf buf "\n")]
                          (when (>= i 0)
                            (emit! (.substring buf 0 (inc i)))
                            (.delete buf 0 (inc i))
                            (recur)))))]
    ;; Because future, pmap and the procs of a flow convey *out*, two threads
    ;; can write at one time.
    (proxy [java.io.Writer] []
      (write
        ([x]
         (locking buf
           (cond
             (string? x)  (.append buf ^String x)
             (integer? x) (.append buf (char (int x)))
             :else        (.append buf ^chars x))
           (emit-lines!)))
        ([x off len]
         ;; append of a CharSequence takes an end index, and append of a
         ;; char[] takes a length.
         (locking buf
           (if (string? x)
             (.append buf ^String x (int off) (+ (int off) (int len)))
             (.append buf ^chars x (int off) (int len)))
           (emit-lines!))))
      (flush [] (locking buf (emit-lines!)))
      (close []
        (locking buf
          (when (pos? (.length buf))
            (emit! (str buf))
            (.setLength buf 0)))))))

(defn- with-run-output
  "(f) with its printed text sent as output trace events. The procs of a flow
   get these bindings from cg.run.flow/make-process."
  [f]
  (with-open [err (trace-writer "err")
              out (trace-writer "out")]
    (binding [*out* out *err* err]
      (f))))

(defn- run-execution! [id body sess]
  (try
    (log/info "Async execution" id "starting")
    (let [summary (with-run-output #(run-in-session sess body))]
      (log/info "Async execution" id "complete," (:count summary) "results")
      (finish-execution! id
                         {:status :complete :result summary}
                         {:outcome "success" :count (:count summary)}))
    (catch Throwable e
      (log/error e "Async execution failed" id)
      (finish-execution! id
                         {:status :failed
                          :result {:error (.getMessage e)
                                   :type (-> e class .getName)}}
                         {:outcome "error" :message (.getMessage e)}))))

(defn execution-start
  "POST /api/execution/start: runs the `code` of the body in the session of
   X-Session-Id (see run-in-session), in a future, and returns
   {:execution-id id}. A request with no session ID or no `code` gets 400, and
   an unknown session gets 404. A `root` in the body becomes the :root of the
   session (see session-input). Only one execution streams at a time, and a
   second gets 409."
  [request]
  (try
    (prune-executions!)
    (let [body (:body request)
          sid (get-session-id request)
          sess (get-session! request)
          _ (when-not (:code body)
              (throw (ex-info "Provide 'code'" {:status 400})))
          id (str (java.util.UUID/randomUUID))
          ;; The mult waits for each tap. A full fixed buffer with no reader
          ;; blocks the global trace stream for the whole process. A dropped
          ;; event shows as a gap in :seq.
          ch (async/chan (async/sliding-buffer 4096))
          entry {:id id :chan ch :status :running :sid sid}
          [_ new] (swap-vals! executions
                              (fn [m] (if (live-execution m) m (assoc m id entry))))]
      (if-not (contains? new id)
        (do (async/close! ch)
            {:status 409
             :body {:error "Another execution is already streaming; trace events are global, so executions serialize"
                    :live-execution-id (:id (live-execution new))}})
        (do (set-session-root! sid (:root body))
            (trace/tap-trace ch)
            (future (run-execution! id body sess))
            {:status 200
             :body {:execution-id id}})))
    (catch Exception e
      (log/error e "Failed to start async execution")
      {:status (or (:status (ex-data e)) 500)
       :body {:error (.getMessage e)
              :type (-> e class .getName)}})))

(defn- write-sse-event!
  "Writes one `data: <json>` frame and flushes. An event that JSON cannot
   serialize becomes a stub, because one bad event must not stop the stream."
  [^java.io.Writer w evt]
  (let [json (try (charred/write-json-str evt)
                  (catch Throwable e
                    (charred/write-json-str {:kind (get evt :kind "unserializable")
                                             :seq (:seq evt)
                                             :ts (:ts evt)
                                             :pid (:pid evt)
                                             :serialization-error (.getMessage e)})))]
    (.write w (str "data: " json "\n\n"))
    (.flush w)))

(defn execution-trace
  "GET /api/execution/:id/trace: an SSE stream of the trace events, to the
   end sentinel. Only one reader for each execution: two readers split it."
  [request]
  (let [id (get-in request [:path-params :id])
        {:keys [chan] :as e} (get @executions id)]
    (if-not e
      {:status 404
       :body {:error (str "No such execution: " id)}}
      {:status 200
       :headers {"Content-Type" "text/event-stream"
                 "Cache-Control" "no-cache"}
       :body (reify protocols/StreamableResponseBody
               (write-body-to-stream [_ _ output-stream]
                 (with-open [w (java.io.OutputStreamWriter.
                                ^java.io.OutputStream output-stream
                                java.nio.charset.StandardCharsets/UTF_8)]
                   (loop []
                     (when-let [evt (async/<!! chan)]
                       (write-sse-event! w evt)
                       (when-not (= "execution-ended" (:kind evt))
                         (recur)))))))})))

(defn execution-result
  "GET /api/execution/:id/result: the status, plus :result when finished
   (the map of run-in-session on success, {:error :type} on failure)."
  [request]
  (let [id (get-in request [:path-params :id])
        e (get @executions id)]
    (if-not e
      {:status 404
       :body {:error (str "No such execution: " id)}}
      {:status 200
       :body (cond-> {:execution-id id
                      :status (name (:status e))}
               (:result e) (assoc :result (:result e)))})))

(defn session-create
  "POST /api/session/create - Create a new isolated session."
  [_request]
  (expire-sessions!)
  (let [sid (str (java.util.UUID/randomUUID))]
    (swap! sessions assoc sid (new-session sid))
    (log/info "Created session" sid)
    {:status 200
     :body {:session-id sid}}))

(defn- tracked-client
  "A Socket over the client socket `s`. (gone! s) runs when the client
   leaves: at the end of its input, or when a read fails. The nREPL server
   uses only the two streams of a client socket."
  ^java.net.Socket [^java.net.Socket s gone!]
  (let [raw (.getInputStream s)
        guard (fn [read]
                (try (let [n (long (read))]
                       (when (neg? n) (gone! s))
                       n)
                     (catch java.io.IOException e (gone! s) (throw e))))
        in (proxy [java.io.InputStream] []
             (read
               ([] (guard #(.read raw)))
               ([b] (guard #(.read raw ^bytes b)))
               ([b off len] (guard #(.read raw ^bytes b (int off) (int len)))))
             (available [] (.available raw))
             (close [] (.close raw)))]
    (proxy [java.net.Socket] []
      (getInputStream [] in)
      (getOutputStream [] (.getOutputStream s))
      (close [] (.close s)))))

(defn- start-repl-server!
  "Starts an nREPL server on the SCI context `ctx`, on 127.0.0.1 and a port
   that the OS assigns. Gives {:socket :port :clients}. The atom :clients
   holds the client sockets that are open. (left!) runs when a client
   leaves."
  [ctx left!]
  (let [clients (atom #{})
        ;; left! comes first, because a session stays while :clients has s.
        gone! (fn [^java.net.Socket s] (left!) (swap! clients disj s) (.close s))
        real (java.net.ServerSocket. (int 0) (int 0) (java.net.InetAddress/getByName "127.0.0.1"))
        socket (proxy [java.net.ServerSocket] []
                 (accept []
                   (let [s (.accept real)]
                     (swap! clients conj s)
                     ;; A stop-repl! between the accept and the conj did not
                     ;; see s.
                     (when (.isClosed real) (gone! s))
                     (tracked-client s gone!)))
                 (close [] (.close real)))]
    ;; This is babashka.nrepl.server/start-server!, with a ServerSocket that
    ;; keeps the client sockets. That server neither keeps nor closes them.
    (sci/future (nrepl-impl/listen (assoc ctx :sessions (atom #{})) socket
                                   {:xform nrepl-mw/default-xform :quiet true}))
    {:socket socket :port (.getLocalPort real) :clients clients}))

(defonce ^:private repl-lock (Object.))

(defn session-repl
  "POST /api/session/repl: starts an nREPL server on the context of the
   session, one time for each session, and gives {:port}. The REPL and the
   runs of the session share their vars."
  [request]
  (try
    (let [sess (get-session! request)
          sid (get-session-id request)
          repl (locking repl-lock
                 (or (get-in @sessions [sid :repl])
                     (let [r (start-repl-server! (:sci-ctx sess) #(touch-session! sid))]
                       (when-not (contains? (swap-session! sid assoc :repl r) sid)
                         (stop-repl! {:repl r})
                         (throw (ex-info "Session not found or expired" {:status 404})))
                       r)))]
      (log/info "REPL of session" sid "on port" (:port repl))
      {:status 200
       :body {:port (:port repl)}})
    (catch Exception e
      (log/error e "Failed to start the session REPL")
      {:status (or (:status (ex-data e)) 500)
       :body {:error (.getMessage e)}})))

(defn session-delete
  "DELETE /api/session/delete: removes the session, and closes its nREPL
   server and the connections of its clients."
  [request]
  (let [sid (get-session-id request)]
    (if (and sid (get @sessions sid))
      (let [[old _] (swap-vals! sessions dissoc sid)]
        (stop-repl! (get old sid))
        (log/info "Deleted session" sid)
        {:status 200
         :body {:status "ok"}})
      {:status 404
       :body {:error "Session not found"}})))

(defn session-load
  "POST /api/session/load: evaluates .cg code in the session. The body has
   `code`, an optional `filename` and an optional `root` for the session (see
   session-input)."
  [request]
  (try
    (let [sess (get-session! request)
          sid (get-session-id request)
          {:keys [code filename root]} (:body request)
          _ (when-not code
              (throw (ex-info "Provide 'code'" {:status 400})))
          _ (set-session-root! sid root)
          label (or filename "<eval>")
          _ (log/info "Loading" label "in session" sid)
          ctx (:sci-ctx sess)
          ;; Bind the entry filename (basename) for the eval. A module file can
          ;; then tell, through cg.run/session-file, whether it is the opened
          ;; file or a load-module dependency.
          _ (binding [run/*session-file* (last (str/split label #"[/\\]"))]
              (run/eval-cg* ctx (str "(do " code "\n)")))
          vars (user-vars ctx)]
      (log/info "Loaded" label "- found" (count vars) "user vars")
      {:status 200
       :body {:status "ok"
              :vars vars}})
    (catch Exception e
      (log/error e "Failed to load .cg code")
      {:status (or (:status (ex-data e)) 500)
       :body {:error (.getMessage e)
              :type (-> e class .getName)}})))

(defn session-vars [request]
  (try
    (let [sess (get-session! request)
          vars (user-vars (:sci-ctx sess))]
      {:status 200
       :body {:vars vars}})
    (catch Exception e
      {:status (or (:status (ex-data e)) 500)
       :body {:error (.getMessage e)}})))

(defn data-var
  "POST /api/data/:var: the dataset of the var as GeoJSON in EPSG:4326, at
   most `limit` rows (5000 when the body has no limit). An optional `bbox` in
   EPSG:4326 keeps the rows that intersect it. A CRS with no name and no
   EPSG code, such as a GeoJSON link crs member, does not reproject: the
   rows go out as they are, and the bbox filters them as EPSG:4326."
  [request]
  (try
    (let [sess (get-session! request)
          var-name (get-in request [:path-params :var])
          {:keys [bbox limit]} (:body request)
          limit (or limit 5000)
          ctx (:sci-ctx sess)
          val (lookup-var-value ctx var-name)]
      (when-not val
        (throw (ex-info (str "Var not found: " var-name) {:var var-name})))
      (when-not (ds/dataset? val)
        (throw (ex-info (str "Var is not a dataset: " var-name) {:var var-name})))
      (let [crs-str (dataset-crs-str val)
            needs-reproject? (and crs-str (not (crs-4326? crs-str)))
            filtered (if (and bbox (= 4 (count bbox)))
                       (let [[x1 y1 x2 y2] bbox
                             bbox-poly-4326 (feature/polygon
                                             [[x1 y1] [x2 y1] [x2 y2] [x1 y2] [x1 y1]])
                             ;; The bbox is in EPSG:4326, but select-intersects
                             ;; filters the dataset in its native CRS. Reproject
                             ;; the bbox, or a 4326 rectangle intersects nothing
                             ;; in a projected dataset.
                             bbox-poly (if needs-reproject?
                                         (geo/transform-geom bbox-poly-4326 "EPSG:4326" crs-str)
                                         bbox-poly-4326)]
                         (ds/select-intersects val bbox-poly))
                       val)
            limited (if (> (ds/row-count filtered) limit)
                      (ds/head filtered limit)
                      filtered)
            served (dataset-in-4326 limited crs-str)
            geojson-str (ds/dataset->geojson-string served)
            fc (charred/read-json geojson-str :key-fn keyword)]
        ;; :total-rows is the row count after the bbox filter and before the
        ;; limit. :returned-rows is the count in this response.
        {:status 200
         :body (assoc fc :crs "EPSG:4326"
                      :total-rows (ds/row-count filtered)
                      :returned-rows (ds/row-count served))}))
    (catch Exception e
      (log/error e "Failed to get data for var")
      {:status (or (:status (ex-data e)) 500)
       :body {:error (.getMessage e)}})))
