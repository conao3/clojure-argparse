(ns argparse.core-test
  (:require
   [argparse.core :as sut]
   [clojure.test :as t]))

(defn- error-data [f]
  (try
    (f)
    nil
    (catch clojure.lang.ExceptionInfo e
      (ex-data e))))

(t/deftest find-if-test
  (let [items [{:a 1} {:b 2} {:c 3}]]
    (t/is (= {:a 1} (sut/find-if #(find % :a) items)))
    (t/is (= {:b 2} (sut/find-if #(find % :b) items)))
    (t/is (nil? (sut/find-if #(find % :z) items)))))

(t/deftest take-test
  (let [argv (atom ["first" "second" "-x"])]
    (t/is (= [] (sut/take! argv 0)))
    (t/is (= ["first" "second"] (sut/take! argv 2)))
    (t/is (= ["-x"] @argv))
    (t/is (thrown-with-msg? Exception #"Value is dash prefixed" (sut/take! argv 1))))
  (t/is (thrown-with-msg? Exception #"Unexpected ending of input" (sut/take! (atom nil) 1))))

(t/deftest parsing-exact-aliases-and-defaults
  (let [parser (-> {}
                   (sut/add-argument ["-v" "--verbose" "--noisy"])
                   (sut/add-argument "-foo" :dest :filename :default "untitled")
                   (sut/add-argument "--baz" :default false))]
    (t/is (= {:verbose nil :filename "untitled" :baz false} (sut/parse-args parser [])))
    (t/is (= {:verbose "last" :filename "sample.txt" :baz false}
             (sut/parse-args parser '("-v" "first" "--noisy" "last" "-foo" "sample.txt"))))
    (t/is (= {:verbose "on" :extra 42}
             (sut/parse-args parser ["--verbose" "on"] {:extra 42})))
    (doseq [token ["--ver" "-fo" "-vv"]]
      (t/is (= {:reason :unknown-option :option token}
               (error-data #(sut/parse-args parser [token "value"])))))))

(t/deftest large-batch-option-lookup
  (let [parser (-> (reduce sut/add-argument {} (map #(str "--o" %) (range 512)))
                   (sut/add-argument ["--alias" "--o511"] :dest :later)
                   (sut/add-argument "--o511=literal" :dest :exact))
        argv (into (vec (repeat 128 "--o511=v")) ["--o511=literal" "value" "--alias=a"])
        expected {:o511 "v" :exact "value" :later "a"}]
    (t/is (= (merge (:default parser) expected) (sut/parse-args parser argv)))
    (t/is (= expected (sut/parse-args parser argv {})))))

(t/deftest single-values-and-diagnostics
  (let [parser (-> {}
                   (sut/add-argument "-x")
                   (sut/add-argument "-1" :dest :one)
                   (sut/add-argument "--empty"))]
    (t/is (= {:x "-1" :one nil :empty ""} (sut/parse-args parser ["-x" "-1" "--empty" ""])))
    (t/is (= "-2.5" (:x (sut/parse-args parser ["-x" "-2.5"]))))
    (t/is (= "-2e-3" (:x (sut/parse-args parser ["-x" "-2e-3"]))))
    (doseq [argv [["-x"] ["-x" "--empty"] ["-x" "-y"] ["-x" "--"]]]
      (t/is (= {:reason :missing-value :option "-x" :expected 1 :received 0}
               (error-data #(sut/parse-args parser argv)))))
    (t/is (thrown-with-msg? clojure.lang.ExceptionInfo #"Argument is required: -x"
                            (sut/parse-args parser ["-x"])))
    (t/is (= {:reason :unexpected-positional :token "value"}
             (error-data #(sut/parse-args parser ["value"]))))
    (doseq [token [nil 123]]
      (t/is (= {:reason :invalid-token :option "-x" :token token}
               (error-data #(sut/parse-args parser ["-x" token])))))))

(t/deftest attached-long-values
  (let [parser (-> {}
                   (sut/add-argument ["-o" "--output"])
                   (sut/add-argument "--pair" :nargs 2)
                   (sut/add-argument "--output=literal" :dest :exact))]
    (doseq [value ["" "a=b=c" "-draft.txt" "--" "-1"]]
      (t/is (= value (:output (sut/parse-args parser [(str "--output=" value)])))))
    (t/is (= ["-first" "-2"] (:pair (sut/parse-args parser ["--pair=-first" "-2"]))))
    (t/is (= "value" (:exact (sut/parse-args parser ["--output=literal" "value"]))))
    (t/is (= {:reason :missing-value :option "--pair" :expected 2 :received 1}
             (error-data #(sut/parse-args parser ["--pair=first" "--output=b"]))))
    (t/is (= {:reason :invalid-token :option "--pair" :token nil}
             (error-data #(sut/parse-args parser ["--pair=first" nil]))))
    (doseq [token ["--out=value" "-o=value"]]
      (t/is (= {:reason :unknown-option :option token}
               (error-data #(sut/parse-args parser [token])))))))

(t/deftest nargs-and-actions
  (let [parser (-> {}
                   (sut/add-argument "--count" :default 15 :action parse-long)
                   (sut/add-argument "--one" :nargs 1)
                   (sut/add-argument "--pair" :nargs 2 :action #(mapv parse-long %))
                   (sut/add-argument ["-v" "--verbose"] :nargs 0 :default false
                                     :action (fn [] true))
                   (sut/add-argument "--empty" :nargs 0)
                   (sut/add-argument "--disabled" :action (constantly false))
                   (sut/add-argument "--nil" :default :unset :action (constantly nil)))]
    (t/is (= {:count 15 :one nil :pair nil :verbose false :empty nil :disabled nil :nil :unset}
             (sut/parse-args parser [])))
    (t/is (= {:count 42 :one ["one"] :pair [2 -3] :verbose true :empty []
              :disabled false :nil nil}
             (sut/parse-args parser ["-v" "--pair" "2" "-3" "--count=42" "--one" "one"
                                     "--empty" "--disabled" "yes" "--nil" "value"])))
    (t/is (= {:reason :missing-value :option "--pair" :expected 2 :received 1}
             (error-data #(sut/parse-args parser ["--pair" "2"]))))
    (t/is (= {:reason :unexpected-value :option "--verbose"}
             (error-data #(sut/parse-args parser ["--verbose="]))))
    (t/is (= {:reason :unexpected-positional :token "value"}
             (error-data #(sut/parse-args parser ["-v" "value"]))))))

(t/deftest malformed-option-specifications
  (doseq [option [nil [] "" "file" ["--valid" 42]]]
    (t/is (= :invalid-option-string
             (:reason (error-data #(sut/add-argument {} option))))))
  (doseq [nargs [-1 1.5 "2" false]]
    (t/is (= {:reason :invalid-nargs :nargs nargs}
             (error-data #(sut/add-argument {} "--option" :nargs nargs)))))
  (t/is (= {:reason :invalid-action :action 42}
           (error-data #(sut/add-argument {} "--option" :action 42)))))

(t/deftest empty-parser-returns-a-map
  (t/is (= {} (sut/parse-args {} [])))
  (t/is (= {} (sut/parse-args nil nil))))

(t/deftest options-without-an-inferable-destination
  (doseq [option ["-" "--" ["-v" "--"]]]
    (t/is (= {:reason :missing-dest :option-string option}
             (error-data #(sut/add-argument {} option)))))
  (t/is (= {:rest "value"}
           (sut/parse-args (sut/add-argument {} "--" :dest :rest) ["--" "value"]))))

(t/deftest shared-destination-defaults
  (let [enable #(sut/add-argument % "--color" :nargs 0 :default true
                                  :action (constantly true))
        disable #(sut/add-argument % "--no-color" :nargs 0 :dest :color
                                   :action (constantly false))]
    (doseq [parser [(-> {} enable disable) (-> {} disable enable)]]
      (t/is (= {:color true} (sut/parse-args parser [])))
      (t/is (= {:color false} (sut/parse-args parser ["--no-color"])))
      (t/is (= {:color true} (sut/parse-args parser ["--no-color" "--color"])))))
  (t/is (= {:x nil}
           (sut/parse-args (-> {}
                               (sut/add-argument "-x" :default 1)
                               (sut/add-argument "-y" :dest :x :default nil))
                           []))))
