;; Copyright 2023-2026 Ingy dot Net
;; This code is licensed under MIT license (See License for details)

;; Glojure implementation of the subset of babashka.process used by
;; YAMLScript, with the babashka semantics: a command string is
;; tokenized, sh captures stdout and stderr, shell inherits the terminal
;; and throws on a nonzero exit, and the :in, :out, :err, :dir, :env and
;; :extra-env options are honored.
;;
;; Every function runs the process to completion and returns a map with
;; :exit, :out, :err and :cmd. The process handle, futures and streams of
;; the babashka version are not provided.

(ns babashka.process
  (:require [clojure.string :as str]))

;;------------------------------------------------------------------------------
;; Arguments
;;------------------------------------------------------------------------------

(defn tokenize
  "Tokenize string to list of individual space separated arguments.
  Single and double quotes group text, and a backslash escapes the next
  character."
  [s]
  (loop [[c & more :as chars] (seq s)
         token ""
         quote nil
         escape false
         tokens []]
    (cond
      (empty? chars)
      (if (= token "") tokens (conj tokens token))

      escape
      (recur more (str token c) quote false tokens)

      (= c \\)
      (recur more token quote true tokens)

      quote
      (if (= c quote)
        (recur more token nil false tokens)
        (recur more (str token c) quote false tokens))

      (or (= c \") (= c \'))
      (recur more token c false tokens)

      (contains? #{\space \tab \newline \return} c)
      (recur more "" nil false
             (if (= token "") tokens (conj tokens token)))

      :else
      (recur more (str token c) quote false tokens))))

(defn- file-exists? [path]
  (let [[_ err] (os.Stat path)]
    (nil? err)))

(defn- parse-args
  "Split the arguments into [opts command-vector]. The first argument may
  be an option map, and the command may be a vector or a string that is
  tokenized unless it names an existing file."
  [args]
  (let [[opts args] (if (map? (first args))
                      [(first args) (rest args)]
                      [{} args])
        args (if (sequential? (first args))
               (concat (first args) (rest args))
               args)
        [cmd & more] args
        cmd (if (string? cmd)
              (if (and (empty? more) (file-exists? cmd))
                [cmd]
                (tokenize cmd))
              (if (nil? cmd) [] [cmd]))
        args (vec (map str (concat cmd more)))]
    (when (empty? args)
      (throw (ex-info "No command specified" {:type ::error})))
    [opts args]))

;;------------------------------------------------------------------------------
;; Options
;;------------------------------------------------------------------------------

(defn- normalize-opts [{:keys [inherit] :as opts}]
  (if inherit
    (merge {:in :inherit :out :inherit :err :inherit} opts)
    opts))

(defn- env-name [k]
  (if (or (keyword? k) (symbol? k))
    (name k)
    (str k)))

(defn- env-map [m]
  (reduce-kv (fn [acc k v] (assoc acc (env-name k) (str v))) {} m))

(defn- environ []
  (reduce
   (fn [acc entry]
     (let [index (str/index-of entry "=")]
       (if index
         (assoc acc (subs entry 0 index) (subs entry (inc index)))
         acc)))
   {}
   (os.Environ)))

(defn- cmd-env
  "The []string environment for the process, or nil to inherit. :env
  replaces the whole environment and :extra-env adds to it."
  [{:keys [env extra-env]}]
  (when (or env extra-env)
    (let [base (if env (env-map env) (environ))
          all (merge base (env-map extra-env))]
      (into-array String (map (fn [[k v]] (str k "=" v)) all)))))

(defn- set-stdin! [cmd in]
  (cond
    (nil? in) nil
    (= in :inherit) (set! (.Stdin cmd) os.Stdin)
    (string? in) (set! (.Stdin cmd) (strings.NewReader in))
    :else (set! (.Stdin cmd) in)))

(defn- open-file [spec path]
  (let [[file err] (if (= spec :append)
                     (os.OpenFile path
                                  (bit-or os.O_APPEND os.O_CREATE os.O_WRONLY)
                                  0644)
                     (os.Create path))]
    (when err
      (throw (ex-info (.Error err) {:type ::error})))
    file))

(defn- output
  "Resolve an :out or :err option into [writer buffer file]. The buffer
  is set when the output is collected, the file when it must be closed."
  [spec inherited path]
  (cond
    (or (nil? spec) (= spec :string) (= spec :bytes))
    (let [buffer (new bytes.Buffer)] [buffer buffer nil])

    (= spec :inherit) [inherited nil nil]
    (= spec :discard) [io.Discard nil nil]
    (string? spec) (let [file (open-file :write spec)] [file nil file])
    (or (= spec :write) (= spec :append))
    (let [file (open-file spec path)] [file nil file])

    :else [spec nil nil]))

(defn- collected [spec buffer]
  (when buffer
    (if (= spec :bytes)
      (.Bytes buffer)
      (.String buffer))))

;;------------------------------------------------------------------------------
;; Execution
;;------------------------------------------------------------------------------

(defn- exit-code [cmd wait-err]
  (if (nil? wait-err)
    0
    (let [state (.ProcessState cmd)]
      (if (nil? state) 1 (.ExitCode state)))))

(defn- run
  "Run the command to completion with the given options and return the
  result map."
  [opts args]
  (let [opts (normalize-opts opts)
        {:keys [in out err dir out-file err-file]} opts
        cmd (apply os:exec.Command (first args) (vec (rest args)))
        env (cmd-env opts)
        [out-w out-buf out-file] (output out os.Stdout out-file)
        [err-w err-buf err-file] (if (= err :out)
                                   [out-w nil nil]
                                   (output err os.Stderr err-file))]
    (when dir (set! (.Dir cmd) (str dir)))
    (when env (set! (.Env cmd) env))
    (set-stdin! cmd in)
    (set! (.Stdout cmd) out-w)
    (set! (.Stderr cmd) err-w)
    (let [start-err (.Start cmd)]
      (when start-err
        (throw (ex-info (.Error start-err) {:type ::error :cmd args}))))
    (let [wait-err (.Wait cmd)
          exit (exit-code cmd wait-err)]
      (when out-file (.Close out-file))
      (when err-file (.Close err-file))
      {:exit exit
       :cmd args
       :out (collected out out-buf)
       :err (if (= err :out) "" (collected err err-buf))})))

(defn check
  "Return the result when the process exited with 0, else throw an
  ex-info whose message is the captured stderr when there is one."
  [proc]
  (let [{:keys [exit err cmd]} proc]
    (if (zero? exit)
      proc
      (throw
       (ex-info
        (if (and (string? err) (not (str/blank? err)))
          err
          (str "Command failed with exit " exit ": " (str/join " " cmd)))
        (assoc proc :type ::error))))))

(defn process
  "Run a command. Output not sent elsewhere by :out and :err is
  collected as strings."
  [& args]
  (let [[opts args] (parse-args args)]
    (run opts args)))

(defn sh
  "Run a command and return its result with :out and :err as strings. The
  exit code is not checked."
  [& args]
  (let [[opts args] (parse-args args)]
    (run (merge {:out :string :err :string} opts) args)))

(defn shell
  "Run a command on the inherited stdin, stdout and stderr and throw when
  it exits nonzero, unless :continue is set."
  [& args]
  (let [[opts args] (parse-args args)
        opts (merge {:in :inherit :out :inherit :err :inherit} opts)
        proc (run opts args)]
    (if (:continue opts) proc (check proc))))

(defn exec
  "Run a command on the inherited stdin, stdout and stderr and exit this
  process with its exit code. The process image is not replaced."
  [& args]
  (let [[opts args] (parse-args args)
        opts (merge {:in :inherit :out :inherit :err :inherit} opts)
        proc (run opts args)]
    (os.Exit (:exit proc))))
