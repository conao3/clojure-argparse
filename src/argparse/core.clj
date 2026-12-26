(ns argparse.core
  (:require
   [clojure.string :as str]
   [clojure.tools.logging :as log]
   [malli.core :as m])
  (:gen-class))

(defn numeric? [s]
  (or (some? (parse-long s))
      (some? (parse-double s))))

(defn find-if [pred lst]
  (first (filter pred lst)))

(defn take!
  "Consume n non-dash-prefixed strings from an atom holding the remaining args."
  [args n]
  (loop [values []]
    (if (>= (count values) n)
      values
      (let [arg (first @args)]
        (when (nil? arg)
          (throw (Exception. "Argument required.  Unexpected ending of input.")))
        (when (str/starts-with? arg "-")
          (throw (Exception. (str "Argument required.  Value is dash prefixed: " arg))))
        (swap! args next)
        (recur (conj values arg))))))

(defn get-option-key [arg]
  (when (or (= "-" arg)
            (= "--" arg))
    (throw (Exception. (str "option-string should not be - or --: " arg))))

  (or
   (when (str/starts-with? arg "---")
     (throw (Exception. (str "option-string should be prefixed - or --: " arg))))
   (when (str/starts-with? arg "--")
     (subs arg 2))
   (when (str/starts-with? arg "-")
     (subs arg 1))
   (throw (Exception. (str "option-string should be prefixed - or --: " arg)))))

(defn add-argument
  "Register an option string or aliases and its optional destination, default,
  action, and number of values. See parse-args for the value shapes."
  [parser option-string & {:keys [action dest default nargs] :as opts}]
  (let [options (cond
                  (string? option-string) [option-string]
                  (seqable? option-string) (seq option-string))]
    (when-not (and (seq options)
                   (every? #(and (string? %) (str/starts-with? % "-")) options))
      (throw (ex-info "Expected one or more dash-prefixed option strings"
                      {:reason :invalid-option-string :option-string option-string})))
    (when (and (some? nargs) (not (nat-int? nargs)))
      (throw (ex-info "nargs must be a non-negative integer"
                      {:reason :invalid-nargs :nargs nargs})))
    (when (and (some? action) (not (ifn? action)))
      (throw (ex-info "action must be callable"
                      {:reason :invalid-action :action action})))
    (let [dest-name (or (some-> dest name)
                        (some-> (find-if #(str/starts-with? % "--") options)
                                (subs 2))
                        (subs (first options) 1))
          _ (when (= "" dest-name)
              (throw (ex-info "dest is required when the option string has no name"
                              {:reason :missing-dest :option-string option-string})))
          dest (keyword dest-name)
          argument (cond-> {:option-string (set options) :dest dest}
                     action (assoc :action action)
                     (some? nargs) (assoc :nargs nargs))]
      (cond-> (update parser :argument #(conj (vec %) argument))
        (or (contains? opts :default)
            (not (contains? (:default parser) dest)))
        (assoc-in [:default dest] default)))))

(defn- option-lookup [{:keys [argument]} args]
  ;; Only pay for an index on large batches. Never realize a lazy argv to size it.
  (if (and (vector? argument) (>= (count argument) 512)
           (counted? args) (>= (count args) 128))
    ;; Earlier registrations win when aliases overlap.
    (into {} (for [arg (rseq argument)
                   alias (:option-string arg)]
               [alias arg]))
    (fn [token] (some #(when ((:option-string %) token) %) argument))))

(defn- match-option [find-option token]
  (or (when-let [argument (find-option token)]
        [argument token nil])
      (when (str/starts-with? token "--")
        (when-let [split (str/index-of token "=" 2)]
          (let [option (subs token 0 split)]
            (when-let [argument (find-option option)]
              [argument option (subs token (inc split))]))))))

(defn- take-values [args values n option]
  (loop [args args, values values]
    (if (= (count values) n)
      [values args]
      (let [arg (first args)]
        (when (or (empty? args)
                  (and (string? arg) (str/starts-with? arg "-") (not (numeric? arg))))
          (throw (ex-info (str "Argument is required: " option)
                          {:reason :missing-value
                           :option option
                           :expected n
                           :received (count values)})))
        (when-not (string? arg)
          (throw (ex-info "Expected an argument string"
                          {:reason :invalid-token :option option :token arg})))
        (recur (next args) (conj values arg))))))

(defn parse-args
  "Parse an argv sequence using exact configured option strings. Without nargs,
  consume one string. Explicit positive nargs produces a vector of that many
  strings. With nargs 0, consume nothing and either invoke a nullary action
  or store an empty vector. Other actions receive the parsed string or vector."
  ([parser args]
   (parse-args parser args (or (:default parser) {})))
  ([parser args res]
   (let [find-option (option-lookup parser args)]
     (loop [remaining (seq args), result res]
       (if remaining
         (let [[token & more] remaining]
           (when-not (string? token)
             (throw (ex-info "Expected an argument string"
                             {:reason :invalid-token :token token})))
           (when-not (str/starts-with? token "-")
             (throw (ex-info (str "Unexpected positional argument: " token)
                             {:reason :unexpected-positional :token token})))
           (let [[{:keys [dest nargs action]} option attached]
                 (or (match-option find-option token)
                     (throw (ex-info (str "Invalid argument: " token)
                                     {:reason :unknown-option :option token})))
                 n (or nargs 1)]
             (when (and (zero? n) (some? attached))
               (throw (ex-info (str "Option does not take a value: " option)
                               {:reason :unexpected-value :option option})))
             (let [[values remaining] (take-values more (if (nil? attached) [] [attached]) n option)
                   value (if (nil? nargs) (first values) values)
                   parsed (cond
                            (nil? action) value
                            (zero? n) (action)
                            :else (action value))]
               (recur (seq remaining) (assoc result dest parsed)))))
         result)))))

(m/=> numeric? [:=> [:cat :string] :boolean])
(m/=> find-if [:=> [:cat ifn? [:seqable :any]] :any])
(m/=> take! [:=> [:cat :any [:int {:min 0}]] [:vector :string]])
(m/=> get-option-key [:=> [:cat :string] :string])
(m/=> add-argument [:=> [:cat [:maybe :map] [:or :string [:seqable :any]] [:* :any]] :map])
(m/=> parse-args [:function
                  [:=> [:cat [:maybe :map] [:seqable :any]] :any]
                  [:=> [:cat [:maybe :map] [:seqable :any] :any] :any]])

(defn -main
  "The entrypoint."
  [& args]
  (log/info args))
