(use dotf-utils)

(defn git/status [repo-dir]
  (defn parse-line [[pfx desc]]
    (def desc (string/trim desc))
    (case pfx
      "??" [:unknown desc]
      "M" [:modified desc]
      "A" [:added desc]
      (error (string "unknown prefix: " pfx))))

  (def cmd-output (run<stdout ["git" "-C" repo-dir "status" "-u" "--short"]))
  (unless cmd-output
    (break nil))

  (->>
    cmd-output
    string/trim
    (string/split "\n")
    (map string/trim)
    (filter (complement empty?))
    (map |(-> (string/split " " $0 0 2) parse-line))))
