(use dotf-utils)

(defn git/status [repo-dir]
  (defn parse-line [[pfx file]]
    (def file (string/trim file))
    (def pfx-map
      {"??" :unknown
       "M" :modified
       "A" :added
       "D" :deleted})
    (def pfx-kw (in pfx-map pfx))
    (assert pfx-kw (string "uknown prefix: " pfx))
    [pfx-kw file])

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
