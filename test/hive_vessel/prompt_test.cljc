(ns hive-vessel.prompt-test
  ":ui/prompt, :ui/cancel-prompt and :ui/take-replies on every standard
   dialect, and the host side of the round trip (hive-vessel.prompt) driven
   through stub executors, one per dialect that can ask. The integration
   suite runs the Elisp and Vim script against a real Emacs and Vim."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-vessel.core :as v]
            [hive-vessel.dialect.elisp :as elisp]
            [hive-vessel.prompt :as p]
            [hive-vessel.schema :as s]
            [hive-vessel.test-util :as tu]
            [hive-vessel.wire :as wire]
            [malli.generator :as mg]))

;; SPDX-License-Identifier: MIT

(def reg (v/standard-registry))

(def asking-vessels
  "Reference vessels whose dialect can ask the human."
  [:emacs :vim :neovim :vscode :web])

(def say-op {:op :olympus/say :agent-id "ling-1"})

(def triggered
  {:op :ui/prompt
   :prompt/id "olympus/say"
   :prompt/text "Say to ling-1: "
   :prompt/reply-op say-op
   :prompt/trigger {:panel/id "olympus/flow" :key "s"}})

(def at-once
  {:op :ui/prompt :prompt/id "q1" :prompt/text "Name? " :prompt/initial "pedro"
   :prompt/reply-op {:op :demo/named}})

(def input-ops
  [triggered at-once
   {:op :ui/cancel-prompt :prompt/id "olympus/say"}
   {:op :ui/take-replies}])

;; =============================================================================
;; Planning
;; =============================================================================

(deftest every-asking-dialect-lowers-every-input-primitive
  (doseq [vessel asking-vessels
          op input-ops]
    (testing (str vessel " " (:op op))
      (let [r (v/plan reg (get v/reference-targets vessel) op)]
        (is (:ok r) (pr-str (:error r)))
        (is (= 1 (count (get-in r [:ok :plan/ops]))))))))

(deftest a-text-vessel-cannot-ask-and-says-so
  (doseq [op input-ops]
    (let [r (v/plan reg (:tmux v/reference-targets) op)]
      (is (= :unsupported (get-in r [:error :failure/reason])) (pr-str (:op op)))
      (is (false? (v/supports? reg (:tmux v/reference-targets) op))))))

(deftest a-malformed-prompt-is-refused-before-any-dialect
  (doseq [bad [(dissoc triggered :prompt/id)
               (dissoc triggered :prompt/reply-op)
               (assoc triggered :prompt/reply-op {:not "an op"})
               (assoc triggered :prompt/trigger {:panel/id "x"})]]
    (is (= :invalid-op (get-in (v/plan reg (:emacs v/reference-targets) bad) [:error :failure/reason]))
        (pr-str bad))))

(def sentinel "zz-reply-op-sentinel-zz")

(defspec the-reply-op-never-reaches-a-vessel 60
  (prop/for-all [op (mg/generator s/Prompt)]
    (let [op (assoc op :prompt/reply-op {:op :secret/reply :secret sentinel})]
      (every? (fn [vessel]
                (let [payload (tu/lowered-payload vessel op)]
                  (and (some? payload)
                       (not (str/includes? (pr-str payload) sentinel))
                       (not (str/includes? (pr-str payload) "secret/reply")))))
              asking-vessels))))

;; =============================================================================
;; Payloads per dialect
;; =============================================================================

(deftest the-elisp-prompt-never-reads-inside-the-eval
  (let [now (tu/lowered-payload :emacs at-once)
        keyed (tu/lowered-payload :emacs triggered)]
    (testing "asked at once: from a zero-delay timer, so emacsclient returns first"
      (is (tu/ordered-in? now ["(run-at-time 0 nil #'hive-vessel--ask" "\"q1\"" "\"Name? \"" "\"pedro\""])))
    (testing "triggered: a key bound in the panel buffer, run by the human"
      (is (tu/ordered-in? keyed [(elisp/string-literal "*hive:olympus/flow*")
                                 "(define-key hive-vessel--prompt-map (kbd \"s\")"
                                 "(lambda () (interactive) (hive-vessel--ask \"olympus/say\""]))
      (is (not (str/includes? keyed "run-at-time"))))
    (testing "read-string appears only inside the defun the timer or key calls"
      (doseq [code [now keyed]]
        (is (= 1 (count (re-seq #"read-string" code))))
        (is (tu/ordered-in? code ["(defun hive-vessel--ask" "read-string"]))))
    (testing "an answer is queued and offered to the reply hook"
      (is (tu/ordered-in? now ["(setq hive-vessel--replies (cons (cons id answer)"
                               "(run-hook-with-args 'hive-vessel-reply-functions id answer)"])))))

(deftest the-elisp-drain-prints-base64-json
  (is (tu/ordered-in? (tu/lowered-payload :emacs {:op :ui/take-replies})
                      ["(base64-encode-string (encode-coding-string" "(json-encode" "'utf-8) t)"])))

(deftest vim-and-neovim-call-the-same-autoload
  (is (= ["call" "hive_vessel#prompt" ["olympus/say" "Say to ling-1: " "" "olympus/flow" "s"]]
         (tu/lowered-payload :vim triggered)))
  (is (= ["call" "hive_vessel#prompt" ["q1" "Name? " "pedro" "" ""]]
         (tu/lowered-payload :vim at-once)))
  (is (= {:nvim/method "nvim_call_function"
          :nvim/params ["hive_vessel#prompt" ["olympus/say" "Say to ling-1: " "" "olympus/flow" "s"]]}
         (tu/lowered-payload :neovim triggered)))
  (is (= ["call" "hive_vessel#cancel_prompt" ["olympus/say"]]
         (tu/lowered-payload :vim {:op :ui/cancel-prompt :prompt/id "olympus/say"})))
  (is (= ["call" "hive_vessel#take_replies" []] (tu/lowered-payload :vim {:op :ui/take-replies}))))

(deftest json-clients-receive-everything-but-the-reply-op
  (is (= {"op" "ui/prompt" "prompt/id" "olympus/say" "prompt/text" "Say to ling-1: "
          "prompt/trigger" {"panel/id" "olympus/flow" "key" "s"}}
         (tu/lowered-payload :web triggered)))
  (testing "a v2 client gets the neutral field names it negotiated"
    (let [r (v/plan reg (assoc (:web v/reference-targets) :vessel/features #{:spans}) triggered)]
      (is (= "ui/prompt" (get-in r [:ok :plan/ops 0 :native/payload "op"]))))))

;; =============================================================================
;; The host side
;; =============================================================================

(deftest answers-become-the-reply-op-and-strangers-stay-strangers
  (let [table (-> p/empty-table (p/ask triggered) (p/ask at-once))
        {:keys [ops unknown table]} (p/resolve-replies table [["olympus/say" "stop and report"]
                                                              ["q1" "ana"]
                                                              ["forged" "rm -rf"]
                                                              ["olympus/say" "and then?"]
                                                              ["q1" "second answer"]])]
    (is (= [(assoc say-op :prompt/id "olympus/say" :prompt/answer "stop and report")
            {:op :demo/named :prompt/id "q1" :prompt/answer "ana"}
            (assoc say-op :prompt/id "olympus/say" :prompt/answer "and then?")]
           ops))
    (is (= [["forged" "rm -rf"] ["q1" "second answer"]] unknown)
        "a one-shot prompt closes on its first answer; an unasked id never becomes an op")
    (is (= #{"olympus/say"} (set (keys table))) "a triggered prompt stays open")
    (is (= {} (p/withdraw table "olympus/say")))))

(defn- elisp-printed
  "What an eval port prints for the Elisp drain answering REPLIES."
  [replies]
  (str "\"" #?(:clj (.encodeToString (java.util.Base64/getEncoder)
                                     (.getBytes ^String (wire/write-json replies) "UTF-8"))
               :cljs (js/btoa (js/unescape (js/encodeURIComponent (wire/write-json replies)))))
       "\""))

(deftest read-replies-reads-every-dialect-and-never-throws
  (is (= [["olympus/say" "olá, ünïcode \"quoted\"\nline"]]
         (p/read-replies (elisp-printed [["olympus/say" "olá, ünïcode \"quoted\"\nline"]]))))
  (is (= [] (p/read-replies "\"\"")) "an empty drain")
  (is (= [["a" "b"]] (p/read-replies [["a" "b"]])) "the editor-wire hub and Neovim answer data")
  (is (= [["a" "b"]] (p/read-replies "[[\"a\",\"b\"]]")) "the vim-channel executor answers raw JSON text")
  (is (= [] (p/read-replies "[]")))
  (doseq [junk [nil 42 "not base64 !!" "\"bm90IGpzb24=\"" {:a 1} [["" "blank id"]] [["a"]] [[1 "b"]]]]
    (is (= [] (p/read-replies junk)) (pr-str junk))))

(deftest a-json-client-posts-one-answer
  (is (= ["olympus/say" "hi"]
         (p/reply-message "{\"op\":\"ui/reply\",\"prompt/id\":\"olympus/say\",\"answer\":\"hi\"}")))
  (is (nil? (p/reply-message "{\"op\":\"ui/other\"}")))
  (is (nil? (p/reply-message "not json"))))

(defn- stub-target
  "A reference VESSEL whose executor records natives and answers ANSWER to
   the drain, as that dialect's real executor would."
  [vessel answer sent]
  (assoc (get v/reference-targets vessel)
         :vessel/execute! (fn [native] (swap! sent conj native) answer)))

(deftest take-replies-round-trips-through-each-executor-port
  (let [table (p/ask p/empty-table triggered)
        expected [(assoc say-op :prompt/id "olympus/say" :prompt/answer "hello")]]
    (doseq [[vessel answer] [[:emacs (elisp-printed [["olympus/say" "hello"]])]
                             [:vim [["olympus/say" "hello"]]]
                             [:neovim [["olympus/say" "hello"]]]
                             [:web [["olympus/say" "hello"]]]]]
      (testing (name vessel)
        (let [sent (atom [])
              r (p/take-replies! reg (stub-target vessel answer sent) table)]
          (is (= expected (:ops r)))
          (is (= table (:table r)))
          (is (= 1 (count @sent)))
          (is (= (get-in v/reference-targets [vessel :vessel/dialect]) (:native/dialect (first @sent)))))))
    (testing "a text vessel reports the drain unsupported instead of inventing answers"
      (is (= :unsupported (get-in (p/take-replies! reg (stub-target :tmux nil (atom [])) table)
                                  [:error :failure/reason]))))
    (testing "an executor that throws is an error, never answers"
      (let [t (assoc (:emacs v/reference-targets) :vessel/execute! (fn [_] (throw (ex-info "down" {}))))]
        (is (= :execute-threw (get-in (p/take-replies! reg t table) [:error :failure/reason])))))))
