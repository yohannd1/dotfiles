# Test suite for the public interface in all libraries here.

(use dotf-acr)
(use dotf-path)
(use dotf-utils)
(use dotf-git)
(use dotf-cli)
(use dotf-json)

(defmacro- assert= [lhs rhs]
  (with-syms [-lhs -rhs]
    ~(let [,-lhs ,lhs
           ,-rhs ,rhs]
       (unless (= ,-lhs ,-rhs)
         (eprint "assert= failed:")
         (eprintf "  (L) %n -> %n" ',lhs ,-lhs)
         (eprintf "  (R) %n -> %n" ',rhs ,-rhs)
         (error "assertion failure (see stderr output)")))))

(defn test-utils []
  # Test stable-sort with plain numbers
  (def arr @[9 8 3 2 1 4])
  (stable-sort arr)
  (assert (deep= arr @[1 2 3 4 8 9]))

  # Test stable-sort with pairs, ordering by the first entry. The ordering
  # should be stable (elements of the same value should keep their relative
  # order).
  (def arr @[[8 "foo"] [2 "abc"] [8 "bar"] [2 "baz"]])
  (stable-sort arr (fn [[a _] [b _]] (compare< a b)))
  (assert (deep= arr @[[2 "abc"] [2 "baz"] [8 "foo"] [8 "bar"]]))

  # Test remove-prefix and remove-suffix
  (assert (= (remove-suffix "@%foo" "oo") "@%f"))
  (assert (= (remove-prefix "foo@%" "fo") "o@%"))

  # Test a simple subprocess that writes to stdout
  (assert (-> (run<stdout ["echo" "HELLO WORLD"]) string/trim
              (= "HELLO WORLD"))))

(defn test-cli []
  (defn multi-in [ds ks]
    (tuple ;(map |(in ds $) ks)))
  (assert (= (multi-in {:a 10 :b 20} [:a :b]) [10 20]))

  (def specs
    '(:description "omg hii"
      :subcommands ({:name foo :args (bar baz abc) :rest others})
      # :options
      # ({:name version :short -v :long --version :help "show version"}
      # {:name opt :short -o :long --opt :help "lovely option innit" :has-arg true}))
      ))
  (def r (parse-args ;specs :in-args '("omg" "foo" "1" "2" "3")))
  (assert (-> r (in :subcmd) (= 'foo)))
  (assert (-> r (in :args) (in 'bar) (= "1")))
  (assert (-> r (in :args) (in 'baz) (= "2")))
  (assert (-> r (in :args) (in 'abc) (= "3")))

  (def specs
    '(:description "omg hii"
      :positional {:args (a b)}))
  (def r (parse-args ;specs :in-args '("omg" "1" "2")))
  (assert (-> r (in :subcmd) nil?))
  (assert (-> r (in :args) (multi-in ['a 'b]) (= ["1" "2"])))

  # TODO: test options
  # TODO: test multiple subcommands
  # TODO: test empty args subcommand
  )

(defn test-acr []
  (def cases
    '(("( ) foo" {:prefix "( )" :content "foo"})
      ("- ( ) foo" {:prefix "( )" :content "foo"})
      ("  - [ ] foo" {:prefix "[ ]" :content "foo"})))
  (each [a b] cases
    (assert (= (acr-parse-task-line a) b))))

(defn test-json []
  (def parse-pairs
    [[`{"a": 10, "b": 20}` {"a" 10 "b" 20}]
     [`[1, 5, 3, 2, 8]` [1 5 3 2 8]]
     [`"foo"` "foo"]])

  (each [lhs rhs] parse-pairs
    (assert= (json/parse lhs) rhs)))

(defn test-all []
  (def to-test
    [["dotf-utils" test-utils]
     ["dotf-cli" test-cli]
     ["dotf-acr" test-acr]
     ["dotf-json" test-json]])

  (each [name func] to-test
    (eprint name ": testing...")
    (func)
    (eprint name ": done!")))
