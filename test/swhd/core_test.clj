(ns swhd.core-test
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.test :refer [deftest is testing]]
            [swhd.core :as daemon]
            [swhd.cache :as cache]
            [swhd.scan :as scan]
            [swhd.test-util :refer [temp-dir delete-recursively]]
            [swhid.core :as swhid]
            [swhid.hash :as h]))

(defn- fake-api
  "swh-api :request hook: answers /known/ with `known-set`, /save/ with an
  accepted save request, /visit/latest/ with `visit` (404 when nil, or
  when `visit-origin` is given and the URL asks for another origin)."
  [known-set & {:keys [visit visit-origin]}]
  (fn [{:keys [uri body]}]
    (cond
      (str/ends-with? uri "/known/")
      {:status 200 :headers {}
       :body (json/generate-string
              (into {} (map (fn [s] [s {:known (contains? known-set s)}]))
                    (json/parse-string body)))}
      (str/includes? uri "/origin/save/")
      {:status 200 :headers {}
       :body (json/generate-string {:save_request_status "accepted"})}
      (str/includes? uri "/visits/")
      {:status 200 :headers {}
       :body (json/generate-string
              (if visit
                [visit {:date "2026-06-01T00:00:00+00:00" :status "partial"}]
                []))}
      (str/includes? uri "/visit/latest/")
      (if (and visit
               (or (nil? visit-origin)
                   (str/includes? uri (str "/origin/" visit-origin "/visit/"))))
        {:status 200 :headers {} :body (json/generate-string visit)}
        {:status 404 :headers {} :body "{}"})
      :else (throw (ex-info "unexpected uri" {:uri uri})))))

(defn- handler-for [known-set cache-file & fake-opts]
  (daemon/make-handler {:cache (cache/init cache-file)
                        :api-opts {:request (apply fake-api known-set fake-opts)}}))

(defn- get-json [handler method uri & [path]]
  (let [resp (handler {:request-method method :uri uri
                       :query-string (when path
                                       (str "path=" (java.net.URLEncoder/encode path "UTF-8")))})]
    [(:status resp) (json/parse-string (:body resp) true)]))

(deftest handler-test
  (let [work (temp-dir "swhd-test")
        project (io/file work "project")
        cache-file (str (io/file work "known.log"))]
    (try
      (.mkdir project)
      (spit (io/file project "a.txt") "aaa\n")
      (let [file-swhid (swhid/swhid->string (h/path-swhid (io/file project "a.txt")))
            handler (handler-for #{file-swhid} cache-file)]
        (testing "/ping"
          (is (= [200 {:pong true :version daemon/version :authenticated false}]
                 (get-json handler :get "/ping")))
          (testing "with a token of its own, even to a client bringing one"
            (let [handler (daemon/make-handler {:cache (cache/init cache-file)
                                                :api-opts {:token "own"}})
                  resp (handler {:request-method :get :uri "/ping"
                                 :headers {"authorization" "Bearer client"}})]
              (is (true? (:authenticated (json/parse-string (:body resp) true)))))))
        (testing "/tree"
          (let [[status body] (get-json handler :get "/tree" (str project))]
            (is (= 200 status))
            (is (true? (get-in body [(keyword "a.txt") :archived])))
            ;; the root directory itself is not known
            (is (false? (get-in body [(keyword ".") :archived])))
            (is (str/starts-with? (get-in body [(keyword ".") :swhid]) "swh:1:dir:"))))
        (testing "/tree gives the provenances the cache holds, asking nothing"
          (let [found (str file-swhid ";origin=https://example.org/lib")
                handler (daemon/make-handler
                         {:cache (cache/init cache-file)
                          :provenance (doto (cache/init-provenance nil)
                                        (cache/add-provenance! file-swhid found))
                          :api-opts {:request (fake-api #{file-swhid})}})
                [_ body] (get-json handler :get "/tree" (str project))]
            (is (= found (get-in body [(keyword "a.txt") :provenance])))
            (is (not (contains? (get body (keyword ".")) :provenance)))))
        (testing "/file + cache persistence"
          (let [[status body] (get-json handler :get "/file" (str (io/file project "a.txt")))]
            (is (= 200 status))
            (is (true? (:archived body)))
            (is (= file-swhid (:swhid body))))
          (is (cache/known? (cache/init cache-file) file-swhid)))
        (testing "/forget keeps what the archive holds: it is not asked again"
          (let [handler (daemon/make-handler
                         {:cache (cache/init cache-file)
                          :api-opts {:request (fn [_] (throw (ex-info "asked" {})))}})]
            (get-json handler :post "/forget")
            (is (true? (:archived (second (get-json handler :get "/file"
                                                    (str (io/file project "a.txt")))))))))
        (testing "unknown route"
          (is (= 404 (first (get-json handler :get "/nope"))))))
      (testing "/save uses the origin remote, in the archive's form"
        (sh/sh "git" "-C" (str project) "init" "-q")
        (sh/sh "git" "-C" (str project) "add" "-A")
        (sh/sh "git" "-C" (str project) "remote" "add" "origin" "https://example.org/repo.git")
        (let [handler (handler-for #{} cache-file)
              [status body] (get-json handler :post "/save" (str project))]
          (is (= 200 status))
          (is (= "accepted" (:save_request_status body)))
          (is (= "https://example.org/repo" (:origin body)))))
      (testing "/save keeps the URL the archive already knows"
        (let [handler (handler-for #{} cache-file
                                   :visit {:date "2026-07-01T03:14:15+00:00"}
                                   :visit-origin "https://example.org/repo.git")
              [_ body] (get-json handler :post "/save" (str project))]
          (is (= "https://example.org/repo.git" (:origin body)))))
      (testing "/file on a repo root excludes .git, like /tree"
        (let [handler (handler-for #{} cache-file)
              [_ tree] (get-json handler :get "/tree" (str project))
              [status body] (get-json handler :get "/file" (str project))]
          (is (= 200 status))
          (is (= (get-in tree [(keyword ".") :swhid]) (:swhid body)))))
      (testing "/file is covered by an archived ancestor directory"
        (let [b (io/file project "b.txt")
              _ (spit b "bbb\n")
              _ (sh/sh "git" "-C" (str project) "add" "b.txt")
              b-swhid (swhid/swhid->string (h/path-swhid b))
              root-swhid (swhid/swhid->string (h/path-swhid project scan/exclude-git))
              handler (handler-for #{root-swhid} cache-file)]
          (is (= [200 {:swhid b-swhid :archived true}]
                 (get-json handler :get "/file" (str b))))
          (is (cache/known? (cache/init cache-file) b-swhid))
          (is (cache/known? (cache/init cache-file) root-swhid))))
      (testing "/origin on an archived repo has the last archival date"
        (let [visit {:date "2026-07-01T03:14:15+00:00" :status "full"
                     :snapshot "0000000000000000000000000000000000000042"}
              handler (handler-for #{} cache-file :visit visit)
              [status body] (get-json handler :get "/origin" (str project))]
          (is (= 200 status))
          (is (= "https://example.org/repo" (:origin body)))
          (is (true? (:archived body)))
          (is (= "2026-07-01T03:14:15+00:00" (:date body)))))
      (testing "/origin falls back on the .git form when that is the archived one"
        (let [handler (handler-for #{} cache-file
                                   :visit {:date "2026-07-01T03:14:15+00:00"}
                                   :visit-origin "https://example.org/repo.git")
              [_ body] (get-json handler :get "/origin" (str project))]
          (is (true? (:archived body)))
          (is (= "https://example.org/repo.git" (:origin body)))))
      (testing "/visits lists the origin's visits, most recent first"
        (let [visit {:date "2026-07-01T03:14:15+00:00" :status "full"
                     :snapshot "0000000000000000000000000000000000000042"}
              handler (handler-for #{} cache-file :visit visit)
              [status body] (get-json handler :get "/visits" (str project))]
          (is (= 200 status))
          (is (= "https://example.org/repo" (:origin body)))
          (is (= ["2026-07-01T03:14:15+00:00" "2026-06-01T00:00:00+00:00"]
                 (mapv :date (:visits body)))))
        (is (= [200 {:origin "https://example.org/repo" :visits []}]
               (get-json (handler-for #{} cache-file) :get "/visits" (str project)))
            "no visits when the origin is not archived")
        (let [resp (handler-for #{} cache-file)
              bad (fn [n] (:status (resp {:request-method :get :uri "/visits"
                                          :query-string (str "path=" (java.net.URLEncoder/encode (str project) "UTF-8")
                                                             "&n=" n)})))]
          (is (= 400 (bad "abc")))
          (is (= 400 (bad "0")))))
      (testing "/origin on an unarchived repo"
        (let [handler (handler-for #{} cache-file)
              [status body] (get-json handler :get "/origin" (str project))]
          (is (= 200 status))
          (is (false? (:archived body)))
          (is (nil? (:date body)))))
      (testing "/save without remote is an error"
        (let [no-remote (io/file work "bare")]
          (.mkdir no-remote)
          (sh/sh "git" "-C" (str no-remote) "init" "-q")
          (let [handler (handler-for #{} cache-file)
                [status body] (get-json handler :post "/save" (str no-remote))]
            (is (= 400 status))
            (is (= "No remote" (:error body))))))
      (testing "/save refuses a remote the archive cannot fetch"
        (let [local (io/file work "local")]
          (.mkdir local)
          (sh/sh "git" "-C" (str local) "init" "-q")
          (sh/sh "git" "-C" (str local) "remote" "add" "origin" "/srv/git/repo")
          (let [calls (atom 0)
                handler (daemon/make-handler
                         {:cache (cache/init cache-file)
                          :api-opts {:request (fn [_] (swap! calls inc) {:status 404 :headers {} :body "{}"})}})
                [status body] (get-json handler :post "/save" (str local))]
            (is (= 400 status))
            (is (= "The origin is not a public URL" (:error body)))
            (is (zero? @calls) "no call to the archive for a local remote")
            (is (= [200 {:origin "/srv/git/repo" :archived false}]
                   (get-json handler :get "/origin" (str local))))
            (is (zero? @calls)))
          (testing "what a private repository holds is not asked about, nor archived"
            (spit (io/file local "a.txt") "aaa\n")
            (sh/sh "git" "-C" (str local) "add" "a.txt")
            (let [a (str (io/file local "a.txt"))
                  cnt (swhid/swhid->string (h/path-swhid (io/file a)))
                  calls (atom 0)
                  ;; an archive that holds everything
                  handler (daemon/make-handler
                           {:cache (cache/init nil)
                            :api-opts {:request (fn [req]
                                                  (swap! calls inc)
                                                  ((fake-api #{cnt}) req))}})
                  check (fn []
                          (is (= [200 {:swhid cnt :archived false}]
                                 (get-json handler :get "/file" a)))
                          (is (= {:swhid cnt :dir? false :archived false}
                                 (:a.txt (second (get-json handler :get "/tree" (str local))))))
                          (let [[status body] (get-json handler :get "/swhid" a)]
                            (is (= [200 cnt false] [status (:swhid body) (:archived body)])))
                          (is (zero? @calls)))]
              (check)
              (testing "without a remote as well"
                (sh/sh "git" "-C" (str local) "remote" "remove" "origin")
                (check))
              (testing "a public origin: the archive is asked"
                (sh/sh "git" "-C" (str local) "remote" "add" "origin" "https://example.org/r")
                (is (= [200 {:swhid cnt :archived true}]
                       (get-json handler :get "/file" a)))
                (is (pos? @calls)))))))
      (testing "/origin outside a repository, /tree on a file, a malformed query"
        (let [handler (handler-for #{} cache-file)]
          (is (= [400 {:error "Not a Git repository"}]
                 (get-json handler :get "/origin" (str work))))
          (is (= [400 {:error "Not a directory"}]
                 (get-json handler :get "/tree" (str (io/file project "a.txt")))))
          (let [resp (handler {:request-method :get :uri "/file" :query-string "path=%zz"})]
            (is (= 400 (:status resp)))
            (is (= "Malformed query string" (:error (json/parse-string (:body resp) true)))))))
      (testing "the remote is the tracked one, else origin, else the only one"
        (let [repo (io/file work "remotes")
              git (fn [& args] (apply sh/sh "git" "-C" (str repo) args))
              origin-of (fn [] (:origin (second (get-json (handler-for #{} cache-file)
                                                          :get "/origin" (str repo)))))]
          (.mkdir repo)
          (git "init" "-q" "-b" "main")
          (git "remote" "add" "upstream" "https://example.org/upstream.git")
          (is (= "https://example.org/upstream" (origin-of)) "the only remote")
          (git "remote" "add" "origin" "https://example.org/origin.git")
          (is (= "https://example.org/origin" (origin-of)) "origin by default")
          (git "config" "branch.main.remote" "upstream")
          (is (= "https://example.org/upstream" (origin-of)) "the tracked remote wins")))
      (finally (delete-recursively work)))))

(deftest upstream-errors-test
  (let [work (temp-dir "swhd-test")
        cache-file (str (io/file work "known.log"))
        repo (io/file work "repo")]
    (try
      (.mkdir repo)
      (sh/sh "git" "-C" (str repo) "init" "-q")
      (sh/sh "git" "-C" (str repo) "remote" "add" "origin" "https://example.org/repo")
      (testing "an error answered by the archive is a 502 with its status"
        (let [handler (daemon/make-handler
                       {:cache (cache/init cache-file)
                        :api-opts {:request (fn [_] {:status 503 :headers {}
                                                     :body "<html>maintenance</html>"})}})
              [status body] (get-json handler :get "/origin" (str repo))]
          (is (= 502 status))
          (is (= 503 (:upstream-status body)))
          (is (= "SWH API error 503" (:error body)))))
      (testing "the reason given by the archive is part of the error"
        (let [handler (daemon/make-handler
                       {:cache (cache/init cache-file)
                        :api-opts {:request (fn [_] {:status 403 :headers {}
                                                     :body "{\"exception\":\"AuthenticationFailed\",\"reason\":\"Bearer token expired\"}"})}})
              [status body] (get-json handler :get "/origin" (str repo))]
          (is (= 502 status))
          (is (= 403 (:upstream-status body)))
          (is (= "SWH API error 403: Bearer token expired" (:error body)))))
      (testing "daemon errors keep their own status"
        (let [handler (handler-for #{} cache-file)]
          (is (= 400 (first (get-json handler :get "/tree"))))
          (is (= 404 (first (get-json handler :get "/nope"))))
          (doseq [route ["/tree" "/file" "/swhid" "/origin"]]
            (is (= [400 {:error "No such path"}]
                   (get-json handler :get route (str (io/file work "missing"))))
                route))))
      (finally (delete-recursively work)))))

(deftest origin-cache-test
  (let [work (temp-dir "swhd-test")
        cache-file (str (io/file work "known.log"))
        repo (io/file work "repo")
        visits (atom 0)
        request (fn [{:keys [uri]}]
                  (cond
                    (str/includes? uri "/visit/latest/")
                    (do (swap! visits inc)
                        {:status 200 :headers {}
                         :body (json/generate-string {:date "2026-07-01T03:14:15+00:00"})})
                    (str/includes? uri "/origin/save/")
                    {:status 200 :headers {}
                     :body (json/generate-string {:save_request_status "accepted"})}
                    :else (throw (ex-info "unexpected uri" {:uri uri}))))
        make (fn [& [ttl]]
               (daemon/make-handler (cond-> {:cache (cache/init cache-file)
                                             :api-opts {:request request}}
                                      ttl (assoc :origin-ttl-ms ttl))))]
    (try
      (.mkdir repo)
      (sh/sh "git" "-C" (str repo) "init" "-q")
      (sh/sh "git" "-C" (str repo) "remote" "add" "origin" "https://example.org/repo.git")
      (spit (io/file repo "a.txt") "aaa\n")
      (sh/sh "git" "-C" (str repo) "add" "a.txt")
      (testing "the archive is asked once per origin, whatever the route"
        (let [handler (make)]
          (get-json handler :get "/origin" (str repo))
          (get-json handler :get "/origin" (str repo))
          (get-json handler :get "/swhid" (str (io/file repo "a.txt")))
          (is (= 1 @visits))
          (testing "a save request forgets the answer"
            (get-json handler :post "/save" (str repo))
            (is (= 1 @visits))
            (get-json handler :get "/origin" (str repo))
            (is (= 2 @visits)))
          (testing "so does a forget request"
            (is (= [200 {:forgotten true}] (get-json handler :post "/forget")))
            (get-json handler :get "/origin" (str repo))
            (is (= 3 @visits)))))
      (testing "the answer expires"
        (let [handler (make 0)]
          (get-json handler :get "/origin" (str repo))
          (get-json handler :get "/origin" (str repo))
          (is (= 5 @visits))))
      (testing "each handler has its own cache"
        (get-json (make) :get "/origin" (str repo))
        (is (= 6 @visits)))
      (finally (delete-recursively work)))))

(deftest provenance-test
  (let [work (temp-dir "swhd-test")
        file (str (io/file work "provenance.log"))
        cnt "swh:1:cnt:94a9ed024d3859793618152ea559a168bbcbb5e2"
        other "swh:1:cnt:0000000000000000000000000000000000000000"
        found (str cnt ";origin=https://example.org/lib;anchor=swh:1:rel:"
                   (apply str (repeat 40 "1")))
        calls (atom 0)
        status (atom 200)
        request (fn [{:keys [uri]}]
                  (swap! calls inc)
                  {:status @status :headers {}
                   :body (if (str/includes? uri (str "/provenance/whereis/" cnt "/"))
                           (json/generate-string found)
                           "null")})
        make (fn [& [ttl]]
               (daemon/make-handler
                (cond-> {:cache (cache/init (str (io/file work "known.log")))
                         :provenance (cache/init-provenance file)
                         :api-opts {:request request}}
                  ttl (assoc :origin-ttl-ms ttl))))
        ask (fn [handler s]
              (let [resp (handler {:request-method :get :uri "/provenance"
                                   :query-string (str "swhid="
                                                      (java.net.URLEncoder/encode s "UTF-8"))})]
                [(:status resp) (json/parse-string (:body resp) true)]))]
    (try
      (testing "found: answered, then from the cache, kept across restarts"
        (let [handler (make)]
          (is (= [200 {:swhid cnt :provenance found}] (ask handler cnt)))
          (is (= [200 {:swhid cnt :provenance found}] (ask handler (str cnt ";lines=1")))
              "qualifiers are dropped")
          (is (= 1 @calls)))
        (is (= [200 {:swhid cnt :provenance found}] (ask (make) cnt)))
        (is (= 1 @calls)))
      (testing "none: remembered for a while only"
        (let [handler (make)]
          (is (= [200 {:swhid other :provenance nil}] (ask handler other)))
          (ask handler other)
          (is (= 2 @calls))
          (testing "until a forget request, which keeps what is found"
            (get-json handler :post "/forget")
            (ask handler other)
            (ask handler cnt)
            (is (= 3 @calls))))
        (let [handler (make 0)]
          (ask handler other)
          (ask handler other)
          (is (= 5 @calls))))
      (testing "the archive's refusal is an upstream error"
        (reset! status 403)
        (let [[code body] (ask (make) other)]
          (is (= 502 code))
          (is (= 403 (:upstream-status body)))))
      (testing "a missing or invalid SWHID is a 400"
        (is (= 400 (first (get-json (make) :get "/provenance"))))
        (is (= 400 (first (ask (make) "swh:1:cnt:zz")))))
      (finally (delete-recursively work)))))

(deftest provenances-test
  (let [cnt "swh:1:cnt:94a9ed024d3859793618152ea559a168bbcbb5e2"
        other "swh:1:cnt:0000000000000000000000000000000000000000"
        found (str cnt ";origin=https://example.org/lib;anchor=swh:1:rel:"
                   (apply str (repeat 40 "1")))
        asked (atom [])
        status (atom 200)
        handler (daemon/make-handler
                 {:cache (cache/init nil)
                  :api-opts {:request
                             (fn [{:keys [body]}]
                               (let [ids (json/parse-string body)]
                                 (swap! asked conj ids)
                                 {:status @status :headers {}
                                  :body (json/generate-string
                                         (mapv #(when (= cnt %) found) ids))}))}})
        ask (fn [body]
              (let [resp (handler {:request-method :post :uri "/provenance"
                                   :body (some-> body java.io.StringReader.)})]
                [(:status resp) (json/parse-string (:body resp))]))
        ids (fn [& ss] (json/generate-string ss))]
    (testing "one request for all, qualifiers dropped, then the caches answer"
      (is (= [200 {cnt found other nil}] (ask (ids (str cnt ";lines=1") other))))
      (is (= [[cnt other]] @asked))
      (is (= [200 {cnt found other nil}] (ask (ids cnt other))))
      (is (= 1 (count @asked))))
    (testing "the archive's refusal is an upstream error"
      (reset! status 403)
      (let [third "swh:1:cnt:1111111111111111111111111111111111111111"
            [code body] (ask (ids third))]
        (is (= 502 code))
        (is (= 403 (get body "upstream-status")))))
    (testing "anything but an array of SWHIDs is a 400"
      (doseq [body [nil "" "{" "{}" "[]" "[1]" "[\"swh:1:cnt:zz\"]"]]
        (is (= 400 (first (ask body))) body)))))

(def ^:private snapshot "0000000000000000000000000000000000000042")

(deftest qualify-test
  (testing "the shared fixture: swh.el's swh--qualify must agree"
    (doseq [{:keys [name core origin snapshot anchor rel lines swhid]}
            (:qualify (json/parse-string (slurp (io/resource "swhd/fixtures.json")) true))]
      (is (= swhid
             (swhid/swhid->string
              (daemon/qualify (swhid/parse core)
                              {:origin origin :snapshot snapshot :anchor anchor
                               :rel rel :lines (when lines [(first lines) (second lines)])})))
          name))))

(deftest client-token-test
  (let [work (temp-dir "swhd-test")
        a (io/file work "a.txt")
        seen (atom [])
        handler (daemon/make-handler
                 {:cache (cache/init (str (io/file work "known.log")))
                  :api-opts {:token "env-token"
                             :request (fn [{:keys [headers]}]
                                        (swap! seen conj (get headers "Authorization"))
                                        {:status 200 :headers {} :body "{}"})}})
        file! (fn [headers]
                (handler {:request-method :get :uri "/file" :headers headers
                          :query-string (str "path=" (java.net.URLEncoder/encode (str a) "UTF-8"))}))]
    (try
      (spit a "aaa\n")
      (file! {"host" "localhost:8642"})
      (file! {"host" "localhost:8642" "authorization" "Bearer client-token"})
      (is (= ["Bearer env-token" "Bearer client-token"] @seen)
          "the client's token takes precedence over the daemon's")
      (finally (delete-recursively work)))))

(deftest logging-test
  (let [work (temp-dir "swhd-test")
        cache-file (str (io/file work "known.log"))
        project (io/file work "project")
        lines (atom [])]
    (try
      (.mkdir project)
      (spit (io/file project "a.txt") "aaa\n")
      (let [handler (daemon/make-handler {:cache (cache/init cache-file)
                                          :api-opts {:request (fake-api #{})}
                                          :log #(swap! lines conj %)})]
        (get-json handler :get "/ping")
        (get-json handler :get "/tree" (str project))
        (get-json handler :get "/tree")
        (is (re-matches #"GET /ping -> 200 \(\d+ ms\)" (first @lines)))
        (is (some #(re-matches #"known: asking the archive about \d+ SWHIDs" %) @lines))
        (is (some #(re-matches #"GET /tree path=.* -> 200 \(\d+ ms\)" %) @lines))
        (is (= "GET /tree -> 400 (0 ms): Missing path parameter"
               (str/replace (last @lines) #"\(\d+ ms\)" "(0 ms)"))))
      (finally (delete-recursively work)))))

(deftest error-handling-test
  (let [work (temp-dir "swhd-test")
        project (io/file work "project")
        cache-file (str (io/file work "known.log"))]
    (try
      (.mkdir project)
      (spit (io/file project "a.txt") "aaa\n")
      (testing "a missing path parameter is a 400"
        (let [handler (handler-for #{} cache-file)]
          (is (= [400 {:error "Missing path parameter"}]
                 (get-json handler :get "/tree")))
          (is (= [400 {:error "Missing path parameter"}]
                 (get-json handler :post "/save")))))
      (testing "an API rate limit surfaces as a 429 with retry-after"
        (let [handler (daemon/make-handler
                       {:cache (cache/init cache-file)
                        :api-opts {:request (fn [_] {:status 429
                                                     :headers {"retry-after" "60"}
                                                     :body ""})}})]
          (is (= [429 {:error "SWH API rate limit" :retry-after 60}]
                 (get-json handler :get "/tree" (str project))))))
      (testing "positive answers received before a 429 stay in the cache"
        (let [many (io/file work "many")
              _ (.mkdir many)
              _ (dotimes [i 1001] (spit (io/file many (str i ".txt")) (str i "\n")))
              calls (atom 0)
              ;; call 1: the directory (unknown); call 2: 1000 files
              ;; (known); call 3: the last file -> 429
              request (fn [{:keys [body]}]
                        (let [n (swap! calls inc)]
                          (if (= n 3)
                            {:status 429 :headers {"retry-after" "60"} :body ""}
                            {:status 200 :headers {}
                             :body (json/generate-string
                                    (into {} (map (fn [s] [s {:known (= n 2)}]))
                                          (json/parse-string body)))})))
              handler (daemon/make-handler {:cache (cache/init cache-file)
                                            :api-opts {:request request}})
              [status] (get-json handler :get "/tree" (str many))]
          (is (= 429 status))
          (is (= 3 @calls))
          (is (= 1000 (count (:known @(cache/init cache-file)))))))
      (testing "positive answers of the directory round stay when the file round gets a 429"
        (let [sub (io/file project "sub")
              _ (.mkdir sub)
              _ (spit (io/file sub "b.txt") "bbb\n")
              sub-swhid (swhid/swhid->string (h/path-swhid sub))
              calls (atom 0)
              request (fn [{:keys [body]}]
                        (if (= 1 (swap! calls inc))
                          {:status 200 :headers {}
                           :body (json/generate-string
                                  (into {} (map (fn [s] [s {:known (= s sub-swhid)}]))
                                        (json/parse-string body)))}
                          {:status 429 :headers {"retry-after" "60"} :body ""}))
              handler (daemon/make-handler {:cache (cache/init cache-file)
                                            :api-opts {:request request}})
              [status] (get-json handler :get "/tree" (str project))]
          (is (= 429 status))
          (is (= 2 @calls))
          (is (cache/known? (cache/init cache-file) sub-swhid))))
      (testing "an unreachable archive is a 503 with a plain message"
        (let [handler (daemon/make-handler
                       {:cache (cache/init cache-file)
                        :api-opts {:request (fn [_] (throw (java.net.ConnectException.)))}})]
          (is (= [503 {:error "Cannot reach the Software Heritage archive"}]
                 (get-json handler :get "/tree" (str project))))))
      (testing "a network failure is a 503 however deeply it is wrapped"
        (let [handler (daemon/make-handler
                       {:cache (cache/init cache-file)
                        :api-opts {:request (fn [_] (throw (ex-info "wrapped" {}
                                                                    (RuntimeException.
                                                                     (java.net.UnknownHostException.)))))}})]
          (is (= 503 (first (get-json handler :get "/tree" (str project)))))))
      (testing "any other IOException is a 500 with its own message"
        (let [handler (daemon/make-handler
                       {:cache (cache/init cache-file)
                        :api-opts {:request (fn [_] (throw (java.io.IOException.
                                                            "Cannot run program \"git\"")))}})]
          (is (= [500 {:error "Cannot run program \"git\""}]
                 (get-json handler :get "/tree" (str project))))))
      (testing "requests from a browser page are refused"
        (let [handler (handler-for #{} cache-file)
              ping (fn [headers]
                     (:status (handler {:request-method :get :uri "/ping" :headers headers})))]
          (is (= 200 (ping {"host" "127.0.0.1:8642"})))
          (is (= 200 (ping {"host" "localhost:8642"})))
          (is (= 200 (ping nil)) "not from a browser")
          (is (= 403 (ping {"host" "evil.example:8642"})) "DNS rebinding")
          (is (= 403 (ping {"host" "127.0.0.1:8642" "origin" "https://evil.example"}))
              "cross-origin request")
          (is (= 403 (ping {"host" "127.0.0.1:8642" "sec-fetch-site" "cross-site"}))
              "a GET embedded in a page carries no Origin")
          (is (= 200 (ping {"host" "127.0.0.1:8642" "sec-fetch-site" "none"}))
              "typed in the address bar")
          (is (= 403 (:status (handler {:request-method :get :uri "/ping" :query-string "path=%zz"
                                        :headers {"host" "evil.example:8642"}})))
              "before the query string is looked at")))
      (finally (delete-recursively work)))))

(deftest swhid-route-test
  (let [work (temp-dir "swhd-test")
        ;; a fresh cache per case: a SWHID found archived stays so
        fresh-cache (fn [] (str (io/file work (str (gensym "known") ".edn"))))
        repo (io/file work "repo")
        git (fn [& args]
              (let [{:keys [exit err]}
                    (apply sh/sh "git" "-C" (str repo)
                           "-c" "user.name=Test" "-c" "user.email=test@example.org" args)]
                (assert (zero? exit) err)))
        a (io/file repo "a.txt")
        sub (io/file repo "sub")
        b (io/file sub "b.txt")]
    (try
      (.mkdir repo)
      (.mkdir sub)
      (spit a "aaa\nbbb\nccc\n")
      (spit b "bbb\n")
      (git "init" "-q" "-b" "main")
      (git "remote" "add" "origin" "git@example.org:me/repo.git")
      (git "add" "-A")
      (git "commit" "-q" "-m" "one")
      (let [cnt (fn [f] (swhid/swhid->string (h/path-swhid f)))
            head (str/trim (:out (sh/sh "git" "-C" (str repo) "rev-parse" "HEAD")))
            rev (str "swh:1:rev:" head)
            visit {:date "2026-07-01T03:14:15+00:00" :status "full" :snapshot snapshot}
            swhid-of (fn [handler f & [lines]]
                       (let [resp (handler {:request-method :get :uri "/swhid"
                                            :query-string (str "path=" (java.net.URLEncoder/encode (str f) "UTF-8")
                                                               (when lines (str "&lines=" lines)))})]
                         [(:status resp) (json/parse-string (:body resp) true)]))]
        (testing "a tracked file in an archived repository gets every qualifier"
          (let [handler (handler-for #{(cnt a) rev} (fresh-cache) :visit visit)
                [status body] (swhid-of handler a "1-2")]
            (is (= 200 status))
            (is (= (str (cnt a)
                        ";origin=https://example.org/me/repo"
                        ";visit=swh:1:snp:" snapshot
                        ";anchor=" rev
                        ";path=/a.txt;lines=1-2")
                   (:swhid body)))
            (is (= (cnt a) (:core body)))
            (is (true? (:archived body)))
            (is (true? (:origin-archived body)))
            (is (= "https://example.org/me/repo" (:origin body)))
            (is (= (str "https://archive.softwareheritage.org/" (:swhid body))
                   (:browse-url body)))))
        (testing "a single line, and a nested path"
          (let [handler (handler-for #{(cnt b) rev} (fresh-cache) :visit visit)
                [_ body] (swhid-of handler b "1")]
            (is (str/ends-with? (:swhid body) ";path=/sub/b.txt;lines=1"))))
        (testing "no lines: the whole file"
          (let [handler (handler-for #{(cnt a) rev} (fresh-cache) :visit visit)
                [_ body] (swhid-of handler a)]
            (is (str/ends-with? (:swhid body) ";path=/a.txt"))))
        (testing "an unarchived HEAD gives no anchor nor path, and the content may still be archived"
          (let [handler (handler-for #{(cnt a)} (fresh-cache) :visit visit)
                [_ body] (swhid-of handler a "2")]
            (is (= (str (cnt a) ";origin=https://example.org/me/repo;visit=swh:1:snp:" snapshot ";lines=2")
                   (:swhid body)))
            (is (true? (:archived body)))))
        (testing "an unarchived origin: origin qualifier only, nothing archived"
          (let [handler (handler-for #{} (fresh-cache))
                [_ body] (swhid-of handler a)]
            (is (= (str (cnt a) ";origin=https://example.org/me/repo") (:swhid body)))
            (is (false? (:archived body)))
            (is (false? (:origin-archived body)))))
        (testing "a directory has no lines"
          (let [handler (handler-for #{} (fresh-cache))]
            (is (str/starts-with? (:swhid (second (swhid-of handler sub))) "swh:1:dir:"))
            (is (= 400 (first (swhid-of handler sub "1-2"))))))
        (testing "an untracked directory is a 400, as for swh.el's direct backend, before the archive is asked"
          (let [new (io/file repo "new")
                asked (atom false)
                handler (daemon/make-handler {:cache (cache/init (fresh-cache))
                                              :api-opts {:request (fn [_] (reset! asked true))}})]
            (.mkdir new)
            (spit (io/file new "c.txt") "ccc\n")
            (is (= [400 {:error (str "Nothing is tracked in " (scan/normalize new))}]
                   (swhid-of handler new)))
            (is (false? @asked))
            (delete-recursively new)))
        (testing "a symbolic link to a directory is the link, as Git stores it: lines apply, and no 400"
          (let [link (io/file repo "link")
                out (io/file work "out")
                ulink (io/file repo "ulink")
                handler (handler-for #{} (fresh-cache))]
            (.mkdir out)
            (java.nio.file.Files/createSymbolicLink (.toPath link) (.toPath (io/file "sub"))
                                                    (make-array java.nio.file.attribute.FileAttribute 0))
            (java.nio.file.Files/createSymbolicLink (.toPath ulink) (.toPath out)
                                                    (make-array java.nio.file.attribute.FileAttribute 0))
            (git "add" "link")
            (let [[status body] (swhid-of handler link "1")]
              (is (= 200 status))
              (is (str/starts-with? (:swhid body) "swh:1:cnt:"))
              (is (str/ends-with? (:swhid body) ";lines=1")))
            (let [[status body] (swhid-of handler ulink)]
              (is (= 200 status))
              (is (str/starts-with? (:swhid body) "swh:1:cnt:")))
            (git "rm" "-q" "--cached" "link")
            (.delete link)
            (.delete ulink)
            (.delete out)))
        (testing "the root directory is anchored at path /"
          (let [handler (handler-for #{rev} (fresh-cache) :visit visit)]
            (is (str/ends-with? (:swhid (second (swhid-of handler repo))) (str ";anchor=" rev ";path=/")))))
        (testing "malformed lines are a 400"
          (doseq [bad ["x-y" "0" "0-3" "5-3" "1-"]]
            (is (= 400 (first (swhid-of (handler-for #{} (fresh-cache)) a bad))) bad)))
        (testing "outside a repository: the bare content SWHID"
          (let [loose (io/file work "loose.txt")]
            (spit loose "loose\n")
            (let [[status body] (swhid-of (handler-for #{} (fresh-cache)) loose "1")]
              (is (= 200 status))
              (is (= (str (cnt loose) ";lines=1") (:swhid body)))
              (is (nil? (:origin body))))))
        (testing "an edited file is not anchored: HEAD does not hold this content"
          (spit a "edited\n")
          (let [handler (handler-for #{rev} (fresh-cache) :visit visit)
                [_ body] (swhid-of handler a "1")]
            (is (= (str (cnt a) ";origin=https://example.org/me/repo;visit=swh:1:snp:" snapshot ";lines=1")
                   (:swhid body)))
            (is (false? (:archived body))))
          (git "checkout" "-q" "a.txt"))
        (testing "an unarchived HEAD: anchored at the most recent archived commit holding the content"
          (spit b "two\n")
          (git "commit" "-q" "-am" "two")
          (let [context (str ";origin=https://example.org/me/repo;visit=swh:1:snp:" snapshot)]
            (is (= (str (cnt a) context ";anchor=" rev ";path=/a.txt")
                   (:swhid (second (swhid-of (handler-for #{(cnt a) rev} (fresh-cache) :visit visit) a)))))
            (testing "nor its ancestors: no anchor"
              (is (= (str (cnt a) context)
                     (:swhid (second (swhid-of (handler-for #{(cnt a)} (fresh-cache) :visit visit) a))))))
            (testing "the archive is asked only about the commits more recent than the first one the cache knows"
              (let [asked (atom [])
                    fake (fake-api #{(cnt a)} :visit visit)
                    c (cache/init (fresh-cache))
                    handler (daemon/make-handler
                             {:cache c
                              :api-opts {:request (fn [{:keys [uri body] :as req}]
                                                    (when (str/ends-with? uri "/known/")
                                                      (swap! asked into (json/parse-string body)))
                                                    (fake req))}})]
                (cache/add! c #{rev})
                (is (str/includes? (:swhid (second (swhid-of handler a))) (str ";anchor=" rev)))
                (is (not-any? #{rev} @asked))))
            (let [old (cnt a)]
              (testing "a file changed since: the archived commit does not hold it"
                (spit a "new\n")
                (git "commit" "-q" "-am" "three")
                (is (= (str (cnt a) context)
                       (:swhid (second (swhid-of (handler-for #{(cnt a) rev} (fresh-cache) :visit visit) a))))))
              (testing "archived: the version of the archived commit, without lines"
                (let [archived-of (fn [handler f & [lines]]
                                    (-> (handler {:request-method :get :uri "/swhid"
                                                  :query-string (str "path=" (java.net.URLEncoder/encode (str f) "UTF-8")
                                                                     (when lines (str "&lines=" lines))
                                                                     "&archived")})
                                        :body
                                        (json/parse-string true)))
                      body (archived-of (handler-for #{rev} (fresh-cache) :visit visit) a "1")]
                  (is (= (str old context ";anchor=" rev ";path=/a.txt") (:swhid body)))
                  (is (= old (:core body)))
                  (is (true? (:archived body)))
                  (is (= rev (:version body)))
                  (testing "a directory"
                    (let [sub-dir (str "swh:1:dir:" (str/trim (:out (sh/sh "git" "-C" (str repo) "rev-parse" (str head ":sub")))))]
                      (is (str/starts-with? (:swhid (archived-of (handler-for #{rev} (fresh-cache) :visit visit) sub))
                                            sub-dir))
                      (testing "taken out of the index: the archive is asked before the 400"
                        (git "rm" "-r" "-q" "--cached" "sub")
                        (is (str/starts-with? (:swhid (archived-of (handler-for #{rev} (fresh-cache) :visit visit) sub))
                                              sub-dir))
                        (is (= (str "Nothing is tracked in " sub)
                               (:error (archived-of (handler-for #{} (fresh-cache) :visit visit) sub))))
                        (git "add" "sub"))))
                  (testing "none archived: the working tree's, with lines"
                    (let [body (archived-of (handler-for #{} (fresh-cache) :visit visit) a "1")]
                      (is (= (str (cnt a) context ";lines=1") (:swhid body)))
                      (is (nil? (:version body))))))))))
        (testing "a repository without a remote: no origin qualifiers"
          (git "remote" "remove" "origin")
          (is (= (cnt a) (:swhid (second (swhid-of (handler-for #{} (fresh-cache)) a)))))))
      (finally (delete-recursively work)))))

(deftest merged-branch-anchor-test
  ;; B -> C (adds a.txt), side from B: X (does not touch a.txt), M merges
  ;; side: X is more recent than C and does not hold a.txt. The archive
  ;; holds X and C.
  (let [work (temp-dir "swhd-test")
        repo (io/file work "repo")
        git (fn [date & args]
              (let [{:keys [exit err out]}
                    (apply sh/sh "git" "-C" (str repo)
                           "-c" "user.name=Test" "-c" "user.email=test@example.org"
                           (concat args [:env (assoc (into {} (System/getenv))
                                                     "GIT_COMMITTER_DATE" (str date " +0000")
                                                     "GIT_AUTHOR_DATE" (str date " +0000"))]))]
                (assert (zero? exit) err)
                (str/trim out)))
        rev #(str "swh:1:rev:" %)
        a (io/file repo "a.txt")
        visit {:date "2026-07-01T03:14:15+00:00" :status "full" :snapshot snapshot}]
    (try
      (.mkdir repo)
      (git 1000000000 "init" "-q" "-b" "main")
      (git 1000000000 "remote" "add" "origin" "https://example.org/me/repo")
      (spit (io/file repo "other.txt") "other\n")
      (git 1000000000 "add" "-A")
      (git 1000000000 "commit" "-q" "-m" "B")
      (let [b (git 1000000000 "rev-parse" "HEAD")]
        (spit a "aaa\n")
        (git 1000001000 "add" "-A")
        (git 1000001000 "commit" "-q" "-m" "C")
        (let [c (git 1000000000 "rev-parse" "HEAD")]
          (git 1000000000 "checkout" "-q" "-b" "side" b)
          (spit (io/file repo "other.txt") "edited\n")
          (git 1000002000 "commit" "-q" "-am" "X")
          (let [x (git 1000000000 "rev-parse" "HEAD")]
            (git 1000000000 "checkout" "-q" "main")
            (git 1000003000 "merge" "-q" "--no-ff" "-m" "M" "side")
            (let [anchor-of (fn [cache-init]
                              (let [cache (cache/init (str (io/file work (str (gensym "known") ".log"))))
                                    handler (daemon/make-handler
                                             {:cache cache
                                              :api-opts {:request (fake-api #{(rev x) (rev c)} :visit visit)}})]
                                (cache/add! cache cache-init)
                                (re-find #"anchor=[^;]+"
                                         (:swhid (second (get-json handler :get "/swhid" (str a)))))))]
              (testing "cold cache: anchored at C, the most recent archived commit holding a.txt"
                (is (= (str "anchor=" (rev c)) (anchor-of #{}))))
              (testing "X already in the cache: the same, as X does not hold a.txt"
                (is (= (str "anchor=" (rev c)) (anchor-of #{(rev x)}))))))))
      (finally (delete-recursively work)))))

(deftest request-parsing-test
  (testing "query strings"
    (is (= {} (daemon/query-params nil)))
    (is (= {"path" "/a b" "n" ""} (daemon/query-params "path=%2Fa%20b&n")))
    (is (= {"path" "/tmp/c++"} (daemon/query-params "path=/tmp/c++")) "+ is literal")
    (is (nil? (daemon/query-params "path=%zz")) "malformed"))
  (testing "bearer tokens"
    (is (= "t0k" (daemon/bearer-token {"authorization" "Bearer t0k"})))
    (is (= "t0k" (daemon/bearer-token {"authorization" "bearer  t0k"})))
    (is (nil? (daemon/bearer-token {"authorization" "Basic dXNlcg=="})))
    (is (nil? (daemon/bearer-token {}))))
  (testing "SWH_API_TOKEN"
    (is (= "t0k" (daemon/env-token "t0k")))
    (is (= "t0k" (daemon/env-token " t0k\n")) "trimmed")
    (is (nil? (daemon/env-token nil)) "unset")
    (is (nil? (daemon/env-token "")) "empty, as SWH_API_TOKEN= in an env file")
    (is (nil? (daemon/env-token "  ")) "blank")))

(deftest origin-upstream-test
  (let [work (temp-dir "swhd-test")
        fresh-cache (fn [] (str (io/file work (str (gensym "known") ".edn"))))
        repo (io/file work "repo")
        git (fn [& args]
              (let [{:keys [exit err out]}
                    (apply sh/sh "git" "-C" (str repo)
                           "-c" "user.name=Test" "-c" "user.email=test@example.org" args)]
                (assert (zero? exit) err)
                (str/trim out)))
        commit (fn [content]
                 (spit (io/file repo "a.txt") content)
                 (git "add" "-A")
                 (git "commit" "-q" "-m" content)
                 (str "swh:1:rev:" (git "rev-parse" "HEAD")))
        visit {:date "2026-07-01T03:14:15+00:00" :status "full" :snapshot snapshot}
        origin-of (fn [handler query]
                    (let [resp (handler {:request-method :get :uri "/origin"
                                         :query-string (str "path=" (java.net.URLEncoder/encode (str repo) "UTF-8")
                                                            query)})]
                      (json/parse-string (:body resp) true)))
        upstream-of (fn [known & fake-opts]
                      (select-keys (origin-of (apply handler-for known (fresh-cache) fake-opts)
                                              "&upstream")
                                   [:upstream :upstream-archived]))]
    (try
      (.mkdir repo)
      (git "init" "-q" "-b" "main")
      (git "remote" "add" "origin" "https://example.org/me/repo.git")
      (let [pushed (commit "one")]
        (testing "a branch without upstream: nothing to tell"
          (is (= {} (upstream-of #{pushed} :visit visit))))
        ;; as after a push: origin/main at the first commit, tracked
        (git "update-ref" "refs/remotes/origin/main" "HEAD")
        (git "config" "branch.main.remote" "origin")
        (git "config" "branch.main.merge" "refs/heads/main")
        (commit "two")
        (testing "without upstream, as before"
          (is (not (contains? (origin-of (handler-for #{pushed} (fresh-cache) :visit visit) "")
                              :upstream))))
        (testing "the upstream, not the unpushed HEAD"
          (is (= {:upstream pushed :upstream-archived true}
                 (upstream-of #{pushed} :visit visit))))
        (testing "an archived origin whose upstream is not yet"
          (is (= {:upstream pushed :upstream-archived false}
                 (upstream-of #{} :visit visit))))
        (testing "an origin not archived: the archive is not asked about the upstream"
          (let [asked (atom [])
                handler (daemon/make-handler
                         {:cache (cache/init (fresh-cache))
                          :api-opts {:request (fn [{:keys [uri] :as req}]
                                                (swap! asked conj uri)
                                                ((fake-api #{pushed}) req))}})
                body (origin-of handler "&upstream")]
            (is (false? (:archived body)))
            (is (not (contains? body :upstream)))
            (is (not-any? #(str/ends-with? % "/known/") @asked))))
        (testing "a local branch as upstream: nothing to tell"
          (git "config" "branch.main.remote" ".")
          (git "config" "branch.main.merge" "refs/heads/main")
          (is (= {} (upstream-of #{pushed} :visit visit)))))
      (finally (delete-recursively work)))))

(deftest edge-paths-test
  (let [work (temp-dir "swhd-test")
        repo (io/file work "repo")
        other (io/file work "other")
        git (fn [dir & args]
              (let [{:keys [exit err]}
                    (apply sh/sh "git" "-C" (str dir)
                           "-c" "user.name=Test" "-c" "user.email=test@example.org" args)]
                (assert (zero? exit) err)))
        link (fn [from to]
               (java.nio.file.Files/createSymbolicLink
                (.toPath from) (.toPath (io/file to))
                (make-array java.nio.file.attribute.FileAttribute 0)))
        lines (atom [])
        handler (daemon/make-handler {:cache (cache/init (str (io/file work "known.log")))
                                      :api-opts {:request (fake-api #{})}
                                      :log #(swap! lines conj %)})
        dangling (io/file repo "dangling")
        vendor (io/file repo "vendor")]
    (try
      (.mkdir repo)
      (.mkdir other)
      (git repo "init" "-q" "-b" "main")
      (git other "init" "-q" "-b" "main")
      (spit (io/file other "o.txt") "o\n")
      (git other "add" "-A")
      (git other "commit" "-q" "-m" "o")
      (link dangling "nowhere")
      (link vendor "../other")
      (git repo "add" "-A")
      (git repo "commit" "-q" "-m" "links")
      (testing "a dangling symbolic link is there, as Git stores it"
        (let [[status body] (get-json handler :get "/file" (str dangling))]
          (is (= 200 status))
          (is (str/starts-with? (:swhid body) "swh:1:cnt:"))))
      (testing "a link to another repository is a link of this one"
        (is (str/starts-with? (:swhid (second (get-json handler :get "/file" (str vendor))))
                              "swh:1:cnt:")))
      (testing "an empty or unnameable path is a 400"
        (is (= [400 {:error "Missing path parameter"}] (get-json handler :get "/tree" "")))
        (is (= [400 {:error "No such path"}] (get-json handler :get "/file" "a\u0000b"))))
      (testing "a request is one line of log, whatever its path"
        (reset! lines [])
        (get-json handler :get "/file" "x\nGET /forged")
        (is (= 1 (count @lines)))
        (is (not (str/includes? (first @lines) "\n"))))
      (finally (delete-recursively work)))))

(deftest archived-version-cache-test
  ;; B adds a.txt, C deletes it, D adds it back. The archive holds B and
  ;; C, and the cache knows C, which has no a.txt.
  (let [work (temp-dir "swhd-test")
        repo (io/file work "repo")
        git (fn [& args]
              (let [{:keys [exit err out]}
                    (apply sh/sh "git" "-C" (str repo)
                           "-c" "user.name=Test" "-c" "user.email=test@example.org" args)]
                (assert (zero? exit) err)
                (str/trim out)))
        a (io/file repo "a.txt")
        rev #(str "swh:1:rev:" (git "rev-parse" %))
        visit {:date "2026-07-01T03:14:15+00:00" :status "full"
               :snapshot "0000000000000000000000000000000000000000"}]
    (try
      (.mkdir repo)
      (git "init" "-q" "-b" "main")
      (git "remote" "add" "origin" "https://example.org/me/repo")
      (spit a "old\n")
      (git "add" "-A")
      (git "commit" "-q" "-m" "B")
      (spit (io/file repo "other.txt") "other\n")
      (git "rm" "-q" "a.txt")
      (git "add" "-A")
      (git "commit" "-q" "-m" "C")
      (spit a "new\n")
      (git "add" "-A")
      (git "commit" "-q" "-m" "D")
      (let [b (rev "HEAD~2")
            c (rev "HEAD~1")
            cache (cache/init (str (io/file work "known.log")))
            handler (daemon/make-handler
                     {:cache cache
                      :api-opts {:request (fake-api #{b c} :visit visit)}})]
        (cache/add! cache #{c})
        (is (= b (:version (json/parse-string
                            (:body (handler {:request-method :get :uri "/swhid"
                                             :query-string (str "archived&path="
                                                                (java.net.URLEncoder/encode (str a) "UTF-8"))}))
                            true)))))
      (finally (delete-recursively work)))))
