(ns scam.interpreter
  (:gen-class))

(require '[clojure.string :as string])


;; parser ---------------------------------------------------

(defn parse-scm
  [expr]

  (def tokens (atom
               ((fn [expr]
                  (doall (filter (fn [x] (not (= x "")))
                                 (string/split
                                  (string/replace
                                   (string/replace expr
                                                   #"\(" " ( ") #"\)" " ) ") #" "))))
                expr)))

  (defn structure
    []
    (if (empty? @tokens)
      (println "input ended prematurely")
      (do
        (def tok (first @tokens))
        (reset! tokens (rest @tokens))
        (cond
          (= tok "(")
          (let [parsed (atom [])]
            (while (not (= (first @tokens) ")"))
              (reset! parsed (conj @parsed (structure))))
            (reset! tokens (rest @tokens))
            @parsed)
          (= tok ")")
          (println "parse error")
          :else
          (try
            (Integer/parseInt tok)
            (catch Exception e
              (try
                (Double/parseDouble tok)
                (catch Exception e
                  (str tok)))))))))

  (structure))


;; env functions ----------------------------------------------

(def ROOT (atom [{"+" +, "-" -, "*" *, "/" /,
                  ">" >, "<" <, "=" =, "not" not,
                  "list" list, "list?" list,
                  "display" printf, "number?" number?,
                  "string?" string?, "str" str}, nil]))

;(def myenv (atom [{"hello" (fn [x] (format "hello, %s" x))}, GLOBALENV]))

(defn make-env
  [keys values parentenv]
  (atom [(zipmap keys values) parentenv]))


(defn search-env
  [env key]
  (let [res (get-in (first @env) [key])
        parentenv (nth @env 1)]
    (if (nil? res)
      (if (nil? parentenv)
        [nil nil]
        (search-env parentenv key))
      [res env])))


(defn replace-in-env-tree
  [env key val]
  (let [[what where] (search-env env key)]
    (if (or (nil? what) (nil? where))
      (reset! env [(assoc (nth @env 0) key val) (nth @env 1)])
      (reset! where [(assoc (nth @where 0) key val)
                     (nth @where 1)])))
  nil)

(defn set-env
  [env key val]
  (reset! env [(assoc (nth @env 0) key val),
               (nth @env 1)])
  nil)


;; evaluator --------------------------------------------------

(defn eval-scm
  [expr env]
  (cond
    (string? expr)
    (nth (search-env env expr) 0)

    (not (vector? expr))
    expr

    (= (first expr) "if")
    (let [test (nth expr 1)
          pos (nth expr 2)
          neg (nth expr 3)]
      (if (eval-scm test env)
        (eval-scm pos env)
        (eval-scm neg env)))

    (= (first expr) "set!")
    (replace-in-env-tree env (nth expr 1) (eval-scm (nth expr 2) env))

    (= (first expr) "lambda")
    (let [args (nth expr 1)
          body (nth expr 2)]
      (fn [& values] (eval-scm body (make-env args values env))))

    (= (first expr) "define")
    (set-env env (nth expr 1) (eval-scm (nth expr 2) env))

    (= (first expr) "quote")
    (nth expr 1)

    :else
    (let [func (eval-scm (nth expr 0) env)
          args (doall (map (fn [exp] (eval-scm exp env)) (rest expr)))]
      (apply func args))))
