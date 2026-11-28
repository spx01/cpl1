;; Run from this directory:  bb portal.clj
;; Port 53755 is the default port of Portal's own remote clients,
;; and the default URL in Tap.hs.
(require '[portal.api :as p])

(def viewers-file "cool_viewers.cljs")

(declare portal)

(defn load-viewers! []
  (try
    (p/eval-str portal (slurp viewers-file))
    (println "[portal] loaded" viewers-file)
    (catch Exception e
      (println "[portal] failed to load" viewers-file ":" (ex-message e)))))

(def portal
  (p/open {:port    53755
           ;; custom viewers don't survive UI reloads, so re-eval on every load
           :on-load load-viewers!
           ;; :launcher :emacs   ; open inside Emacs instead of a browser window
           }))

(println "Portal up; POST EDN/JSON to http://localhost:53755/submit  (Ctrl-C to quit)")

;; keep the process alive, hot-reloading the viewer file when it changes
(loop [last-mod 0]
  (Thread/sleep 500)
  (let [m (.lastModified (java.io.File. viewers-file))]
    (when (and (pos? last-mod) (not= m last-mod))
      (load-viewers!))
    (recur m)))
