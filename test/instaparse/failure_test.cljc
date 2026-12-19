(ns instaparse.failure-test
  (:require
    [clojure.string :as str]
    [instaparse.core :as insta]
    [instaparse.failure :refer [marker pprint-failure]]
    #?(:clj [clojure.test :refer [deftest are is testing]]
       :cljs [cljs.test]))
  #?(:cljs (:require-macros
             [cljs.test :refer [is are deftest testing]])))

;; Tests new marker function by counting the number of tabs in both text
;; and marker lines to make sure the count is the same.
(deftest marker-test
  (let [text           "\t\ti'm a sample error line with tabs."
        n              16
        marker         (marker text n)]
    (let [text-tabs   (count (filter #{"\t"} text))
          marker-tabs (count (filter #{"\t"} marker))]
      (is (= text-tabs marker-tabs)))))

(deftest pprint-failure-test
  (let [request {:line 3
                 :column 16
                 :text "\t\ti'm a sample error line with tabs."
                 :reason [{:tag :string :expecting "A"}]}
        nl (println-str)]
    (is (= (with-out-str (pprint-failure request))
           (str "Parse error at line 3, column 16:" nl
                (:text request) nl
                "\t\t             ^" nl
                "Expected:" nl
                "\"A\"" nl)))))

;; Issue #241. CRLF counts as two characters in the input index but one line break.
(deftest newline-failure-test
  (let [p (insta/parser "Start = (#'[^x]+' | <'xx'>)+")
        eof (insta/parser "Start = #'[^x]+' 'x'")]
    (doseq [[parser input index line column text caret]
            [[p   "\rxa"          1 2 1 "xa"  "^"]
             [p   "\nxa"          1 2 1 "xa"  "^"]
             [p   "\r\nxa"        2 2 1 "xa"  "^"]
             [p   "a\r\nbxa"      4 2 2 "bxa" " ^"]
             [p   "\r\n\r\nxa"    4 3 1 "xa"  "^"]
             [p   "a\rb\nc\r\nxa" 7 4 1 "xa"  "^"]
             [eof "a\r\n"         3 2 1 ""    "^"]
             [eof "a\r\nb"        4 2 2 "b"   " ^"]]]
      (testing (pr-str input)
        (let [result (parser input)]
          (is (insta/failure? result))
          (is (= [index line column text]
                 ((juxt :index :line :column :text) result)))
          (is (= [text caret]
                 (take 2 (rest (str/split-lines (pr-str result)))))))))))
