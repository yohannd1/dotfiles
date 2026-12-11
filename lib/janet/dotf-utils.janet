(defn run<
  ``Run a subprocess and communicate with it.

  Starts it with the program name and arguments from `args`, and receives
  options in `opts`.

  Valid fields for `opts` are :in, :out and :err, referring to said descriptors
  of the running process. For each specified one, a fiber is started with the
  objective of processing (reading or writing) the pipe of the subprocess.

  As such, the possible values are:
  - a string/buffer, which is read from in the case of :in, and written into
  otherwise;
  - a function, which receives the pipe and runs in the event loop reading or
  writing to it;

  Returns once all fibers, and the subprocess, are finished.``
  [args &opt opts]

  (default opts {})

  (defn setup-reader
    "Sets up a reader for `name` (:out or :err)"
    [name pipe]
    (def val (get opts name))
    (cond
      (true? val)
      (let [buf @""]
        (defn func []
          (while (def x (:read pipe 4096))
            (buffer/push-string buf x)))
        {:return buf :job func})

      (function? val)
      (let [buf @""]
        (defn func []
          (defer (:close pipe)
            (val pipe)))
        {:return buf :job func})

      (error (string "bad argument for " name " of type " (type val)))))

  (defn setup-writer
    "Sets up a writer for `name` (:in)"
    [name pipe]
    (def val (get opts name))
    (cond
      (bytes? val)
      (do
        (defn func []
          (defer (:close pipe)
            (:write pipe val)))
        {:return nil :job func})

      (function? val)
      (do
        (defn func []
          (defer (:close pipe)
            (val pipe)))
        {:return nil :job func})

      (error (string "bad argument for " name " of type " (type val)))))

  (def setup-funcs
    {:in setup-writer
     :out setup-reader
     :err setup-reader})

  (def wanted-pipes (->> setup-funcs keys (filter |(truthy? (in opts $)))))

  (def spawn-opts @{})
  (each name wanted-pipes
    (set (spawn-opts name) :pipe))
  (def proc (os/spawn args :p spawn-opts))

  (def ret @{})
  (def jobs @[])

  (each name wanted-pipes
    (def setup (in setup-funcs name))
    (def pipe (in proc name))
    (def ret2 (setup name pipe))
    (when (def job (in ret2 :job))
      (array/push jobs job))
    (set (ret name) (in ret2 :return)))

  (defn wait-job []
    (set (ret :code) (:wait proc)))
  (array/push jobs wait-job)

  (defer
    (each name wanted-pipes
      (:close (in proc name)))
    (ev/go-gather jobs)
    ret))

(defn run<stdout
  "Runs the specified command and returns either its stdout (if successful) or
  nil (if not successful)."
  [args]

  (def {:code code :out out} (run< args {:out true}))
  (if (zero? code) out nil))

(defn exec-then-exit
  "Executes the program `args` and exits with its exit code."
  [args]
  (-> (os/execute args :p) (os/exit)))

(defn exec-replace
  "Executes the program `args` through POSIX `exec`, if available.
  If not available, forwards to exec-then-exit."
  [args]
  (compif (dyn 'os/posix-exec)
    (os/posix-exec args :p)
    (exec-then-exit args)))

(defn fzagnostic
  ```
  Invokes fzagnostic with the provided arguments.

  On success, returns a tuple `[n s]` (where `n` is the index of the choice and
  `s` is the text string); on failure/cancellation, returns nil.
  ```
  [choices &named message starting-number error-func]

  (default error-func error)
  (default starting-number 0)

  (def entry-fmt
    (let [last-idx (dec (+ starting-number (length choices)))
          idx-string-len (-> last-idx (string) (length))]
      (string "%0" idx-string-len "d : %s\n")))

  (var arglist ["fzagnostic"])
  (unless (nil? message)
    (set arglist (tuple ;arglist "-p" message)))

  (defn write [f]
    (for i 0 (length choices)
      (def str (string/format entry-fmt (+ i starting-number) (in choices i)))
      (:write f str)))

  (as?->
    (run< arglist {:in write :out true}) .x
    (match .x
      {:code 0 :out data} (string/trim data)
      _ nil)
    (let [[num-str rest] (string/split " " .x 0 2)]
      (if-let [num (scan-number num-str)]
        [(- num starting-number) rest]
        (-> "bad input (%q is not a number)"
            (string/format num-str) (error-func))))))

(defn readline-agnostic
  "Invokes readline-agnostic with the provided arguments.
  Returns the input (as a string) on success, nil on failure/cancellation."
  [&named prompt-msg]

  (var args [])

  (unless (nil? prompt-msg)
    (set args [;args "-p" prompt-msg]))

  (string/trim (run<stdout ["readline-agnostic" ;args])))

(defmacro with-cwd
  "Executes `body` with `cwd` as the current working directory."
  [cwd & body]

  (def v-orig (gensym))
  ~(do
     (def ,v-orig (os/cwd))
     (os/cd ,cwd)
     (defer (os/cd ,v-orig) ,;body)))

(defn die
  "Print a formatted error message and exit with a code."
  [code fmt & args]

  (eprinf "error: ")
  (eprintf fmt ;args)
  (os/exit code))

(defmacro try-brief
  "Shorthand for trying something and quitting if it errors out."
  [& body]

  ~(try
     (do ,;body)
     ([err] (die 1 "%s" err))))

(defn acquire-lock
  "Attempt to acquire a lock. Waits for it to be available, and returns a struct with a :unlock method, which can be used to free the lock."
  [file]

  (assert (string? file))
  (def cmdline ["flock" file "sh" "-c" "echo x; read _"])
  (def proc (os/spawn cmdline :px {:in :pipe :out :pipe}))
  (def {:out p-out} proc)

  (:read p-out 1)
  (:close p-out)

  (defn unlock [self]
    (when (self :locked)
      (set (self :locked) false)
      (let [{:in p-in} (self :proc)]
        (:write p-in "ok\n")
        (:close p-in))))

  @{:proc proc
    :locked true
    :unlock unlock})

(defmacro with-lock
  "Runs `body` in a locked scope of `file`."
  [file & body]

  (with-syms [lock]
    ~(let [,lock (acquire-lock ,file)]
       (defer (:unlock ,lock)
         ,;body))))

(defn make-set
  "Make a set whose entries are `entries`."
  [entries]

  (def ret @{})
  (each x entries
    (set (ret x) true))
  (table/to-struct ret))

(defn getenv-or-die
  "Get the value of an environment variable, or die if it does not exist."
  [name]

  (def val (os/getenv name))
  (if (nil? val)
    (die 1 "env var \"%s\" is not set" name)
    val))

# Adapted from https://github.com/janet-lang/janet/discussions/1211#discussioncomment-6339830
(defn stream-lines
  "Return a coroutine that iterates through lines of a stream.It is the stream equivalent to file/lines."
  [stream &opt chunk-size]

  (default chunk-size 2048)
  (coro
    (var buf @"")
    (var start 0)
    (while (:read stream chunk-size buf)
      (while (def end (string/find "\n" buf start))
        (def result (string/slice buf 0 end))
        (set buf (buffer/slice buf (inc end)))
        (set start 0)
        (yield result))
      (set start (length buf)))
    (when (> start 0)
      (yield (string buf)))))

(defn remove-suffix
  "Remove `suffix` from the end of the string `str`."
  [str suffix]

  (def end-idx (- (length str) (length suffix)))
  (assert (= (string/slice str end-idx) suffix))
  (string/slice str 0 end-idx))

(defn remove-prefix
  "Remove `prefix` from the start of the string `str`."
  [str prefix]

  (assert (string/has-prefix? prefix str))
  (string/slice str (length prefix)))

(defn stable-sort
  "A stable, though probably very slow, sorting algorithm."
  [arr &opt cmp<]

  # TODO: better sorting algorithm here! this is O(n^2) ffs

  (assert (array? arr))
  (default cmp< compare<)
  (def arr-len (length arr))

  (loop [step :range [0 (- arr-len 1)]
         i :range [0 (- arr-len step 1)]
         :let [i2 (inc i)]]
    (def e (in arr i))
    (def e2 (in arr i2))
    (when (cmp< e2 e)
      (set (arr i) e2)
      (set (arr i2) e))))

(defn edit-file [path &named lnum replace]
  (def editor (os/getenv "EDITOR" "vi"))
  (def args @[editor])
  (unless (nil? lnum)
    # only push this argument if it's supported
    (def valid-editors ["vi" "vim" "nvim" "dotf.wrap.editor"])
    (when (some |(= $ editor) valid-editors)
      (array/push args (string "+" lnum))))
  (array/push args path)
  (if replace
    (exec-replace args)
    (os/execute args :p)))

(defmacro letrec [name binds & body]
  (assert (symbol? name))
  (assert (indexed? binds))
  (def binds-p (partition 2 binds))
  (def lvalues (map first binds-p))
  (def rvalues (map last binds-p))
  ~(let [,name (fn ,name [,;lvalues] ,;body)]
     (,name ,;rvalues)))

(comment
  [SUPERSEDED STUFF HERE]

  # use "print-table" from dotf-tui instead
  (defmacro with-auto-tab [opts cap & body]
    (assert (tuple? cap) "`cap` must be a tuple")
    (assert (= (length cap) 1) "`cap` must have a single entry")
    (def [cap0] cap)

    (with-syms [opts-sym in-sep out-sep cmd out-file proc in-pipe]
      ~(let [,opts-sym ,opts
             ,in-sep (in ,opts-sym :in-sep ",")
             ,out-sep (in ,opts-sym :out-sep " ")
             ,out-file (in ,opts-sym :out stdout)
             ,cmd ["column" "-t" "-s" ,in-sep "-o" ,out-sep]
             ,proc (os/spawn ,cmd :p {:in :pipe :out ,out-file})
             ,in-pipe (in ,proc :in)
             ,cap0 ,in-pipe]
         (defer (do (:close ,in-pipe) (:wait ,proc))
           ,;body))))
  )

(defn shuffle
  "Shuffle an array."
  [arr &opt start end]

  (def i-start (or start 0))
  (def i-end (or end (length arr)))
  (loop [i :range [i-start i-end]]
    (def j (-> (math/random) (* (- i-end i-start 1)) (math/round) (+ i-start)))
    (def tmp (in arr i))
    (set (arr i) (in arr j))
    (set (arr j) tmp)))
