(ns swhd.core
  "Local daemon behind swh.el: computes SWHIDs (swhid-clj), checks them
  against the Software Heritage archive (swh-api), caches positive
  answers, and serves a small JSON API over HTTP on 127.0.0.1.

  GET  /ping             liveness check, with the daemon's version and
                         whether it has a token of its own
  GET  /tree?path=DIR    every artifact of the directory: swhid, dir?,
                         archived (Merkle-pruned: an archived directory
                         covers everything under it), and provenance
                         when the provenance cache holds it
  GET  /file?path=FILE   one artifact: swhid, archived (a directory
                         path yields its dir SWHID); in a Git repo, an
                         archived ancestor directory covers it
  GET  /swhid?path=FILE[&lines=A[-B]][&archived]
                         the artifact as a qualified SWHID (origin,
                         visit, anchor, path, lines), verified against
                         the archive, with its browse URL; a 400 for a
                         directory where nothing is tracked; with
                         archived, the version the archive holds,
                         without lines (the working tree's, with them,
                         when it holds none; a directory where nothing
                         is tracked is a 400 only then)
  GET  /origin?path=DIR[&upstream]
                         the repo's origin remote in the archive:
                         archived, date of the last archival; with
                         upstream, for an archived origin, also the
                         current branch's upstream as a revision SWHID
                         and whether the archive holds it
  GET  /visits?path=DIR[&n=10]
                         the last n archival visits of the origin
  POST /save?path=DIR    save code now on the repo's origin remote
  POST /forget           forget what may have changed in the archive:
                         every origin's status, and that it knows no
                         provenance for an artifact; what the archive
                         holds is kept
  GET  /provenance?swhid=SWHID
                         where the archive found the artifact: the
                         qualified SWHID (origin, anchor) of its
                         provenance API, null when none; needs a token
                         with the provenance permission
  POST /provenance       the same for many: the body is a JSON array of
                         SWHIDs, the answer an object giving each core
                         SWHID its provenance, null when none

  Inside a Git repository without a public origin (no remote, or one
  the archive could not fetch), /tree, /file and /swhid ask the archive
  nothing, not even with hashes: nothing there is archived.

  Environment: SWHD_PORT (default 8642), SWH_API_TOKEN (a client's own
  Authorization: Bearer header takes precedence)."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [org.httpkit.server :as srv]
            [swh.api.v1 :as api]
            [swhd.cache :as cache]
            [swhd.git :as git]
            [swhd.origin :as origin]
            [swhd.scan :as scan]
            [swhid.core :as swhid]
            [swhid.qualifier :as q]))

;;; HTTP plumbing

(def version
  "This daemon's version, which /ping gives: clients such as swh.el use
  it to tell an outdated daemon. Bump it with each release tag."
  "0.11.0")

(defn- fail
  "Throw a daemon error answered with HTTP `status`."
  [status msg & [data]]
  (throw (ex-info msg (assoc data :swhd/status status))))

(defn query-params
  "The query string as a map, nil when it cannot be decoded. A \"+\" is
  a plus sign, not a space: clients encode spaces as %20, and a path
  such as /tmp/c++ must reach us as is."
  [query-string]
  (try
    (into {}
          (for [kv (str/split (or query-string "") #"&")
                :when (seq kv)
                :let [[k v] (str/split kv #"=" 2)]]
            [k (java.net.URLDecoder/decode (str/replace (or v "") "+" "%2B") "UTF-8")]))
    (catch IllegalArgumentException _ nil)))

(defn bearer-token
  "The token of the request's Authorization: Bearer header, if any."
  [headers]
  (some->> (get headers "authorization")
           (re-find #"(?i)^bearer\s+(\S+)$")
           second))

(defn- respond
  "A response whose `body` (a map) the handler serializes to JSON."
  [status body]
  {:status status :body body})

(defn- unreachable?
  "True when `e`, or one of its causes, is a network failure. Other
  IOExceptions (git not on the PATH, an unreadable file) are not: they
  have nothing to do with the archive."
  [e]
  (some #(or (instance? java.net.SocketException %)
             (instance? java.net.UnknownHostException %)
             (instance? java.net.http.HttpTimeoutException %))
        (take-while some? (iterate ex-cause e))))

(defn- error-response
  "JSON error for an exception. Daemon errors carry their HTTP status
  under :swhd/status; an error answered by the archive (swh-api puts
  its status under :status) is a 502 with that status as
  :upstream-status and the reason it gives, if any, appended to the
  error message (\"Bearer token expired...\"); a rate limit a 429, an
  unreachable archive (see `unreachable?`) a 503; anything else a 500."
  [e]
  (let [{:keys [rate-limited retry-after status body] swhd-status :swhd/status}
        (ex-data e)
        ;; ex-message is nil for a bare NPE and the like
        msg (or (ex-message e) (str (class e)))]
    (cond
      rate-limited (respond 429 {:error "SWH API rate limit" :retry-after retry-after})
      swhd-status (respond swhd-status {:error msg})
      status (respond 502 {:error (if-let [reason (when (map? body) (get body "reason"))]
                                    (str msg ": " reason)
                                    msg)
                           :upstream-status status})
      (unreachable? e)
      (respond 503 {:error "Cannot reach the Software Heritage archive"})
      :else (respond 500 {:error msg}))))

(defn- local-request?
  "True unless the request comes from a browser page: a cross-origin
  request carries an Origin header, or, a GET that a page embeds (an
  image, a script) having none, a Sec-Fetch-Site header that tells so;
  DNS rebinding carries a foreign Host. Requests without a Host header
  (not from a browser) are accepted."
  [headers]
  (let [host (some-> (get headers "host") (str/replace #":\d+$" ""))]
    (and (nil? (get headers "origin"))
         (contains? #{nil "same-origin" "none"} (get headers "sec-fetch-site"))
         (or (nil? host) (contains? #{"127.0.0.1" "localhost"} host)))))

(defn log-stderr
  "Default logger: one line on stderr."
  [msg]
  (binding [*out* *err*]
    (println (str (.truncatedTo (java.time.Instant/now) java.time.temporal.ChronoUnit/SECONDS)
                  " " msg))))

;;; Archive access, through the caches
;;
;; A context map `ctx` holds what every route needs:
;;   :cache       swhd.cache, archived SWHIDs (persistent)
;;   :api-opts    swh.api.v1 options (token, base-url, :request hook)
;;   :known-fn    api/known caching its positive answers, see `known-fn`
;;   :origin-opts swhd.origin/lookup options (visits cache, ttl, log)

(defn- known-fn
  "api/known on `api-opts`, caching every positive answer as soon as it
  arrives: those of each call that succeeds, and those of the batches
  that succeeded within a call that fails (swh-api puts them under
  :partial in the metadata of the ex-data). A 429 halfway through a
  large scan is thus not paid twice, whichever round it hits."
  [cache api-opts log]
  (fn [swhids]
    (log (format "known: asking the archive about %d SWHIDs" (count swhids)))
    (try
      (let [result (api/known swhids api-opts)]
        (cache/add! cache (scan/positives result))
        result)
      (catch clojure.lang.ExceptionInfo e
        (cache/add! cache (scan/positives (:partial (meta (ex-data e)))))
        (throw e)))))

(defn- lookup!
  "swhd.scan/status of the `artifact` against the cache, which also
  learns what an archived ancestor covers (the API's answers are already
  in it, see `known-fn`)."
  [{:keys [cache known-fn]} artifact]
  (let [{:keys [newly-known] :as result}
        (scan/status artifact known-fn #(cache/known? cache %))]
    (cache/add! cache newly-known)
    result))

(defn- private?
  "True when `path` is inside a Git repository without a public origin:
  no remote, or one the archive could not fetch."
  [path]
  (when-let [repo (scan/repo-root (scan/normalize path))]
    (not (some-> (git/remote-url repo) origin/normalize origin/public?))))

(defn- unasked
  "`ctx` knowing nothing and asking nothing: for what a private
  repository holds (see `private?`), which is not archived whatever
  the archive would say, and not told to it, not even as hashes."
  [ctx]
  (assoc ctx
         :cache (cache/init nil)
         :provenance (cache/init-provenance nil)
         :known-fn (constantly {})))

(defn- core-swhid!
  "The core SWHID string of `s`, a 400 when it is not a SWHID."
  [s]
  (when-not s (fail 400 "Missing swhid parameter"))
  (try (swhid/swhid->string (swhid/core-swhid (swhid/parse s)))
       (catch clojure.lang.ExceptionInfo _
         (fail 400 "Invalid SWHID" {:swhid s}))))

(defn- provenance!
  "Where the archive found the core SWHID string `s`, as
  swh.api.v1/whereis says: from the provenance cache, which keeps what
  is found for good, else from the archive. That it knows none is
  remembered in `misses` for `ttl-ms`: the archive may get it."
  [{:keys [provenance misses ttl-ms api-opts log]} s]
  (or (cache/provenance provenance s)
      (let [now (System/currentTimeMillis)]
        (when-not (origin/fresh (get @misses s) now ttl-ms)
          (log (str "provenance: asking the archive about " s))
          (if-let [found (api/whereis s api-opts)]
            (do (cache/add-provenance! provenance s found)
                (swap! misses dissoc s)
                found)
            (do (swap! misses assoc s {:value true :at now})
                nil))))))

(defn- provenances!
  "`provenance!` for all the core SWHID strings `ss`: {s found-or-nil}.
  Only what neither the cache nor `misses` tells goes to the archive, in
  one go; what a failure leaves behind is kept like the rest."
  [{:keys [provenance misses ttl-ms api-opts log]} ss]
  (let [now (System/currentTimeMillis)
        told (into {}
                   (keep (fn [s]
                           (if-let [found (cache/provenance provenance s)]
                             [s found]
                             (when (origin/fresh (get @misses s) now ttl-ms)
                               [s nil]))))
                   ss)
        ask (vec (remove #(contains? told %) (distinct ss)))
        remember! (fn [answers]
                    (doseq [[s found] answers]
                      (if found
                        (do (cache/add-provenance! provenance s found)
                            (swap! misses dissoc s))
                        (swap! misses assoc s {:value true :at now}))))]
    (if (empty? ask)
      told
      (do
        (log (format "provenance: asking the archive about %d SWHIDs" (count ask)))
        (let [answers (try (api/whereare ask api-opts)
                           (catch clojure.lang.ExceptionInfo e
                             (remember! (:partial (meta (ex-data e))))
                             (throw e)))]
          (remember! answers)
          (merge told answers))))))

(defn- with-provenances
  "The `tree` of swhd.scan/scan, each node the provenance cache holds a
  provenance for carrying it: what is known already, never asked."
  [{:keys [provenance]} tree]
  (into (sorted-map)
        (map (fn [[p {:keys [swhid] :as node}]]
               [p (if-let [found (cache/provenance provenance swhid)]
                    (assoc node :provenance found)
                    node)]))
        tree))

(defn- resolve-origin!
  "swhd.origin/lookup for the repository holding `path`, with the
  repository's root under :repo; a 400 outside a Git repository or
  without a remote."
  [{:keys [api-opts origin-opts]} path]
  (let [repo (or (scan/repo-root (scan/normalize path))
                 (fail 400 "Not a Git repository" {:path path}))]
    (assoc (or (origin/lookup repo api-opts origin-opts)
               (fail 400 "No remote" {:path path}))
           :repo repo)))

(defn- archived?
  "True when the archive holds the core SWHID string `s`: the cache
  first, then the archive."
  [{:keys [cache known-fn]} s]
  (boolean (or (cache/known? cache s) (get (known-fn [s]) s))))

(defn- revision
  "The commit hash `commit` as a core revision SWHID string."
  [commit]
  (swhid/swhid->string (swhid/make :revision commit)))

(defn- upstream-revision
  "The upstream of `repo`'s current branch as a core revision SWHID
  string, see swhd.git/upstream-commit."
  [repo]
  (some-> (git/upstream-commit repo) revision))

;;; Qualified SWHIDs

(defn- parse-lines
  "\"9-15\" -> [9 15], \"9\" -> [9 nil]; nil for nil; a 400 otherwise,
  by the rules of the lines qualifier (swhid.qualifier)."
  [s]
  (when s
    (try (:lines (q/parse (str "lines=" s)))
         (catch clojure.lang.ExceptionInfo _
           (fail 400 "Invalid lines parameter (expected N or N-M, from 1, N <= M)"
                 {:lines s})))))

(defn qualify
  "`core` (a SWHID map) with the qualifiers its context allows: origin
  when `origin` is public, visit when the archive has a `snapshot` of
  it, `anchor` (a core revision SWHID string) when given, path (`rel`,
  \"/\"-separated from the repository root, \".\" for the root itself,
  which is path \"/\") only with an anchor, and `lines` ([from to])."
  [core {:keys [origin snapshot anchor rel lines]}]
  (let [public? (and origin (origin/public? origin))]
    (cond-> core
      public? (swhid/with-origin origin)
      (and public? snapshot) (swhid/with-visit (swhid/make :snapshot snapshot))
      anchor (swhid/with-anchor anchor)
      (and anchor rel) (swhid/with-path (if (= rel ".") "/" (str "/" rel)))
      lines (swhid/with-lines (first lines) (second lines)))))

(def ^:private anchor-candidates-max
  "Number of the most recent commits that may anchor a SWHID; beyond
  them, only the commit that last changed the artifact may."
  100)

(defn- holds?
  "True when `commit` of `repo` holds the object whose `hash` is given at
  `rel`."
  [repo commit rel hash]
  (= hash (git/object-at repo commit rel)))

(defn- archived-commits
  "Those of `commits` (hashes, most recent first) the archive holds,
  lazily and in order. The archive is asked once, only about those more
  recent than the first one the cache knows."
  [{:keys [cache known-fn]} commits]
  (let [cached? #(cache/known? cache (revision %))
        unknown (map revision (take-while (complement cached?) commits))
        answer (if (seq unknown) (known-fn unknown) {})]
    (filter #(or (cached? %) (get answer (revision %))) commits)))

(defn- anchor-candidates
  "Commits of HEAD's history that may hold the object whose `hash` is
  given at `rel`, most recent first: an anchor must hold the content the
  identifier is about. From HEAD back to the commit that last changed
  `rel`, the most recent `anchor-candidates-max` and that one; a commit
  merged from another branch may not hold it (see `holds?`). None when
  HEAD does not hold it (an edited or untracked file is not in it)."
  [repo rel hash]
  (when (holds? repo "HEAD" rel hash)
    (when-let [changed (git/last-change repo rel)]
      (distinct (concat (git/rev-list repo anchor-candidates-max "--not" (str changed "^@"))
                        [changed])))))

(defn- archived-anchor
  "The most recent of the `anchor-candidates` that holds the object and
  the archive holds, as a core revision SWHID string, nil when none:
  HEAD when the archive holds it, else an older commit. Those that do
  not hold it are set aside first: `archived-commits` stops asking the
  archive at the first commit the cache knows, which must then be one
  that holds it, or an older one holding it would never be asked about."
  [ctx repo rel hash]
  (some->> (anchor-candidates repo rel hash)
           (filter #(holds? repo % rel hash))
           (archived-commits ctx)
           first
           revision))

(defn- archived-version
  "The version of the artifact at `rel` the archive holds: that of the
  most recent of HEAD's last `anchor-candidates-max` commits the archive
  holds and that has one of the same kind, a directory when `dir?`, as
  [commit hash]; nil when none. Those without one are set aside first,
  for the reason `archived-anchor` tells."
  [ctx repo rel dir?]
  (let [commits (git/rev-list repo anchor-candidates-max)
        versions (zipmap commits
                         (map #(git/object-at repo % rel (if dir? "tree" "blob")) commits))]
    (when-let [commit (first (archived-commits ctx (filter versions commits)))]
      [commit (versions commit)])))

(defn- browse-base
  "Web root of the archive instance `api-opts` points at."
  [api-opts]
  (str/replace (or (:base-url api-opts) api/default-base-url) #"/api/1/?$" ""))

(defn- nothing-tracked!
  "A 400 when the `artifact` at `path` is a directory of a Git
  repository where nothing is tracked: it stands for its tracked
  working tree, which is then empty."
  [{:keys [dir? repo tracked?]} path]
  (when (and dir? repo (not tracked?))
    (fail 400 (str "Nothing is tracked in " (scan/normalize path)) {:path path})))

(defn- qualified-swhid
  "The artifact at `path` as a qualified SWHID (see `qualify`),
  verified against the archive: its content, and as anchor the most
  recent commit that holds this content at this path and the archive
  knows (see `archived-anchor`). A 400 when nothing is tracked in a
  directory of a repository (see `nothing-tracked!`), before the
  archive is asked.
  With `archived?`, the version the archive holds instead, anchored at
  its commit and without `lines` (see `archived-version`), with that
  commit under :version; the working tree's, with `lines`, when there
  is none, and the 400 of a directory where nothing is tracked only
  then: the archive may hold a version of a directory taken out of the
  index."
  [{:keys [api-opts origin-opts] :as ctx} path lines archived?]
  (let [{:keys [dir? repo] :as artifact} (scan/artifact path)
        _ (when-not archived? (nothing-tracked! artifact path))
        _ (when (and lines dir?)
            (fail 400 "lines apply to a file, not a directory" {:path path}))
        rel (when repo (scan/relpath repo (scan/normalize path)))
        {:keys [origin visit]} (when repo (origin/lookup repo api-opts origin-opts))
        public? (and origin (origin/public? origin))
        [commit hash] (when (and archived? public?) (archived-version ctx repo rel dir?))
        _ (when-not commit (nothing-tracked! artifact path))
        {:keys [swhid archived]} (if commit
                                   {:swhid (swhid/swhid->string
                                            (swhid/make (if dir? :directory :content) hash))
                                    :archived true}
                                   (lookup! (cond-> ctx (and repo (not public?)) unasked)
                                            artifact))
        core (swhid/parse swhid)
        anchor (cond commit (revision commit)
                     public? (archived-anchor ctx repo rel (:hash core)))
        qualified (swhid/swhid->string
                   (qualify core {:origin origin
                                  :snapshot (:snapshot visit)
                                  :anchor anchor
                                  :rel rel
                                  :lines (when-not commit lines)}))]
    (cond-> {:swhid qualified
             :core swhid
             :archived archived
             :browse-url (str (browse-base api-opts) "/" qualified)}
      origin (assoc :origin origin :origin-archived (some? visit))
      commit (assoc :version anchor))))

;;; Routes
;;
;; A route takes the context and the query params and answers with
;; `respond`; `routes` maps [method uri] to it.

(defn- path!
  "The \"path\" of `params`, which the routes about a file or a directory
  need, and must exist: a 400 otherwise."
  [params]
  (let [path (get params "path")]
    (when (empty? path) (fail 400 "Missing path parameter"))
    (when-not (scan/exists? path)
      (fail 400 "No such path" {:path path}))
    path))

(defn- directory!
  "`path` as a normalized directory, a 400 otherwise."
  [path]
  (let [f (scan/normalize path)]
    (when-not (.isDirectory f)
      (fail 400 "Not a directory" {:path path}))
    f))

(defn- get-ping [{:keys [authenticated]} _]
  (respond 200 {:pong true :version version :authenticated authenticated}))

(defn- get-tree [ctx params]
  (let [dir (directory! (path! params))
        {:keys [cache known-fn] :as ctx} (cond-> ctx (private? dir) unasked)]
    (respond 200 (with-provenances ctx (scan/scan dir known-fn #(cache/known? cache %))))))

(defn- get-file [ctx params]
  (let [path (path! params)]
    (respond 200 (select-keys (lookup! (cond-> ctx (private? path) unasked)
                                       (scan/artifact path))
                              [:swhid :archived]))))

(defn- get-swhid [ctx params]
  (respond 200 (qualified-swhid ctx (path! params) (parse-lines (get params "lines"))
                                (contains? params "archived"))))

(defn- get-origin [ctx params]
  (let [{:keys [repo origin visit]} (resolve-origin! ctx (path! params))
        ;; only an archived origin, hence a public one: the archive
        ;; is not told about the commits of a private repo
        upstream (when (and (contains? params "upstream") visit)
                   (upstream-revision repo))]
    (respond 200 (cond-> (merge {:origin origin :archived (some? visit)}
                                (select-keys visit [:date :status :snapshot]))
                   upstream (assoc :upstream upstream
                                   :upstream-archived (archived? ctx upstream))))))

(defn- get-visits [{:keys [api-opts] :as ctx} params]
  ;; n first: resolving the origin may ask the archive
  (let [n (if-let [raw (get params "n")] (parse-long raw) 10)
        _ (when-not (pos-int? n)
            (fail 400 "Invalid n parameter" {:n (get params "n")}))
        {:keys [origin visit]} (resolve-origin! ctx (path! params))]
    (respond 200 {:origin origin
                  :visits (if visit
                            (api/visits origin (assoc api-opts :per-page n))
                            [])})))

(defn- get-provenance [ctx params]
  (let [s (core-swhid! (get params "swhid"))]
    (respond 200 {:swhid s :provenance (provenance! ctx s)})))

(defn- swhids-in
  "The SWHID strings of the JSON array `body`, an input stream or nil; a
  400 for anything else."
  [body]
  (let [swhids (try (some-> body slurp json/parse-string)
                    (catch Exception _ nil))]
    (when-not (and (sequential? swhids) (seq swhids) (every? string? swhids))
      (fail 400 "The body must be a JSON array of SWHIDs"))
    swhids))

(defn- post-provenance [ctx {:keys [body]}]
  (respond 200 (provenances! ctx (mapv core-swhid! (swhids-in body)))))

(defn- post-save [{:keys [api-opts origin-opts] :as ctx} params]
  ;; save under the URL the archive already knows, if any
  (let [{:keys [origin]} (resolve-origin! ctx (path! params))]
    (when-not (origin/public? origin)
      (fail 400 "The origin is not a public URL" {:origin origin}))
    (let [saved (api/save-code-now! origin api-opts)]
      ;; the archive's answer about this origin is about to change
      (origin/forget! (:cache origin-opts) origin)
      (respond 200 (assoc saved :origin origin)))))

(defn- post-forget [{:keys [misses] {visits :cache} :origin-opts} _params]
  ;; what the archive holds stays so: the SWHIDs it holds (:cache) and
  ;; the provenances found (:provenance) are kept
  (reset! visits {})
  (reset! misses {})
  (respond 200 {:forgotten true}))

(def ^:private routes
  "[method uri] -> the route answering it, see the namespace's doc."
  {[:get "/ping"] get-ping
   [:get "/tree"] get-tree
   [:get "/file"] get-file
   [:get "/swhid"] get-swhid
   [:get "/origin"] get-origin
   [:get "/visits"] get-visits
   [:get "/provenance"] get-provenance
   [:post "/provenance"] post-provenance
   [:post "/save"] post-save
   [:post "/forget"] post-forget})

(defn- route
  "Response for `request` with its query `params`, and its body under
  :body among them: a 404 off `routes`."
  [ctx {:keys [request-method uri body]} params]
  (if-let [answer (routes [request-method uri])]
    (answer ctx (assoc params :body body))
    (respond 404 {:error "not found"})))

(defn- handle
  "The {:status :body} answer to `req` with `params`, its decoded query
  string (nil when malformed): a 403 off localhost, else the route's
  answer, or the error it threw, see `error-response`. `ctx-for` gives
  the context for the token the request brings, if any."
  [ctx-for {:keys [headers query-string] :as req} params]
  (try (when-not (local-request? headers)
         (fail 403 "Forbidden: not a local request"))
       (route (ctx-for (bearer-token headers)) req
              (or params (fail 400 "Malformed query string" {:query query-string})))
       (catch Exception e (error-response e))))

(defn- log-request!
  "One line to `log` about `req` with `params`, answered `status` and
  `body` in `ms`: method, route, path, status, duration, error. One
  whatever the request says: a decoded newline would forge another."
  [log {:keys [request-method uri]} params status body ms]
  (log (str/replace (str (str/upper-case (name request-method)) " " uri
                         (when-let [p (get params "path")] (str " path=" p))
                         " -> " status " (" ms " ms)"
                         (when (>= status 400) (str ": " (:error body))))
                    #"\p{Cntrl}" " ")))

(defn make-handler
  "Ring-style handler. `api-opts` is passed to swh.api.v1 calls, with
  the token of a request's Authorization header when there is one;
  `log`, when given, receives one line per request (method, route,
  status, duration, error) and per call to the archive. What the
  archive says about an origin is remembered for `origin-ttl-ms`
  (swhd.origin/default-ttl-ms) and forgotten by a save request; that
  it knows no provenance for an artifact, as long. POST /forget
  forgets both. The provenances it finds go to `provenance`
  (swhd.cache/init-provenance), in memory by default."
  [{:keys [cache provenance api-opts log origin-ttl-ms]}]
  (let [log (or log (fn [_]))
        ttl-ms (or origin-ttl-ms origin/default-ttl-ms)
        visits (atom {})
        provenance (or provenance (cache/init-provenance nil))
        misses (atom {})
        ;; the daemon's own token, which clients without one rely on
        authenticated (some? (:token api-opts))
        make-ctx (fn [api-opts]
                   {:cache cache
                    :authenticated authenticated
                    :provenance provenance
                    :misses misses
                    :ttl-ms ttl-ms
                    :log log
                    :api-opts api-opts
                    :known-fn (known-fn cache api-opts log)
                    :origin-opts {:cache visits :log log :ttl-ms ttl-ms}})
        ctx (make-ctx api-opts)
        ;; a client may bring its own token, as swh.el does
        ctx-for (fn [token] (if token (make-ctx (assoc api-opts :token token)) ctx))]
    (fn [{:keys [query-string] :as req}]
      (let [start (System/nanoTime)
            params (query-params query-string)
            {:keys [status body]} (handle ctx-for req params)]
        (log-request! log req params status body
                      (quot (- (System/nanoTime) start) 1000000))
        {:status status
         :headers {"Content-Type" "application/json"}
         :body (json/generate-string body)}))))

(defn env-token
  "The token in the SWH_API_TOKEN value `raw`, nil when it is unset or
  blank: an empty token would be sent as a malformed Authorization
  header, which the archive rejects on every call."
  [raw]
  (when-not (str/blank? raw)
    (str/trim raw)))

(defn- port-from-env
  "SWHD_PORT as a port number, 8642 when unset; exits on a bad value
  rather than listening where the clients do not expect it."
  []
  (if-let [raw (System/getenv "SWHD_PORT")]
    (let [port (parse-long raw)]
      (if (and port (< 0 port 65536))
        port
        (do (log-stderr (str "swhd: invalid SWHD_PORT: " (pr-str raw)))
            (System/exit 1))))
    8642))

(defn -main [& args]
  (when (some #{"--version"} args)
    (println "swhd" version)
    (System/exit 0))
  (let [port (port-from-env)
        token (env-token (System/getenv "SWH_API_TOKEN"))
        handler (make-handler (assoc (cache/init-defaults log-stderr)
                                     :api-opts (when token {:token token})
                                     :log log-stderr))]
    (srv/run-server handler {:port port :ip "127.0.0.1"})
    (log-stderr (str "swhd listening on http://127.0.0.1:" port
                     (when token " (authenticated)")))
    @(promise)))
