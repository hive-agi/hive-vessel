(ns hive-vessel.peer-wire.session-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-vessel.peer-wire.codec :as codec]
            [hive-vessel.peer-wire.schema :as schema]
            [hive-vessel.peer-wire.session :as session]))

;; SPDX-License-Identifier: MIT

(defn- sent [step]
  (mapv second (filter #(= :send (first %)) (:effects step))))

(defn- resolved [step]
  (mapv rest (filter #(= :resolve (first %)) (:effects step))))

(defn- invoked [step]
  (mapv rest (filter #(= :invoke (first %)) (:effects step))))

(deftest frames-are-transport-neutral-and-direction-free
  (let [call (codec/call 7 "memory/search" {"query" "peer"})
        reply (codec/reply 7 (codec/ok ["match"]))]
    (is (= :call (codec/classify call)))
    (is (= :reply (codec/classify reply)))
    (is (= 7 (codec/frame-id call)))
    (is (= "memory/search" (codec/operation call)))
    (is (= {"query" "peer"} (codec/params call)))
    (is (= ["match"] (get (codec/result reply) "value")))
    (is (schema/validate schema/CallFrame call))
    (is (schema/validate schema/ReplyFrame reply)))
  (doseq [invalid [nil [] {}
                   {"type" "call" "wire" 1 "id" 0 "op" "x" "params" {}}
                   {"type" "call" "wire" 2 "id" 1 "op" "x" "params" {}}
                   {"type" "reply" "wire" 1 "id" 1 "result" {}}]]
    (is (= :invalid (codec/classify invalid)))
    (is (nil? (codec/frame-id invalid)))))

(deftest simultaneous-calls-in-both-directions
  (let [a0 (session/init #{"local-only"})
        b0 (session/init #{"cluster-only"})
        a1 (session/step a0 [:call "cluster-only" {"n" 1}] 0)
        b1 (session/step b0 [:call "local-only" {"n" 2}] 0)
        a-call (first (sent a1))
        b-call (first (sent b1))
        b2 (session/step (:state b1) [:frame a-call] 0)
        a2 (session/step (:state a1) [:frame b-call] 0)]
    (testing "each direction independently starts at request id 1"
      (is (= 1 (:request-id a1)))
      (is (= 1 (:request-id b1)))
      (is (= 2 (get-in a1 [:state :next-request])))
      (is (= 2 (get-in b1 [:state :next-request]))))
    (testing "the remote's supported operation is invoked, never rejected by the caller"
      (is (= [[1 "cluster-only" {"n" 1}]] (invoked b2)))
      (is (= [[1 "local-only" {"n" 2}]] (invoked a2))))
    (testing "the same numeric identities correlate within each direction's own table"
      (let [a-reply (session/step (:state a2) [:frame
                                               (codec/reply 1 (codec/ok "cluster-answer"))] 1)
            b-reply (session/step (:state b2) [:frame
                                               (codec/reply 1 (codec/ok "local-answer"))] 1)]
        (is (= [[1 (codec/ok "cluster-answer")]] (resolved a-reply)))
        (is (= [[1 (codec/ok "local-answer")]] (resolved b-reply)))
        (is (empty? (get-in a-reply [:state :pending])))
        (is (empty? (get-in b-reply [:state :pending])))))))

(deftest distinct-identities-and-out-of-order-replies
  (let [r1 (session/step (session/init #{}) [:call "one" {}] 0)
        r2 (session/step (:state r1) [:call "two" {}] 1)
        r3 (session/step (:state r2) [:frame (codec/reply 2 (codec/ok "second"))] 2)
        r4 (session/step (:state r3) [:frame (codec/reply 1 (codec/ok "first"))] 3)]
    (is (= [1 2] (mapv :request-id [r1 r2])))
    (is (= #{1 2} (set (keys (get-in r2 [:state :pending])))))
    (is (= [[2 (codec/ok "second")]] (resolved r3)))
    (is (= {1 {:op "one" :deadline 5000}} (get-in r3 [:state :pending])))
    (is (= [[1 (codec/ok "first")]] (resolved r4)))
    (is (empty? (get-in r4 [:state :pending])))))

(deftest unknown-operations-and-duplicate-or-unknown-replies
  (let [r (session/step (session/init #{"known"})
                        [:frame (codec/call 4 "not-registered" {})] 0)
        duplicate (session/step (session/init #{})
                                [:frame (codec/reply 999 (codec/ok "unknown"))] 0)]
    (is (= [[4 "wire/unknown-op"]]
           (mapv (fn [frame]
                   [(codec/frame-id frame)
                    (get-in (codec/result frame) ["error" "code"])])
                 (sent r))))
    (is (empty? (invoked r)))
    (is (= [] (:effects duplicate)))
    (is (= [] (:effects (session/step (session/init #{}) [:frame {"bad" true}] 0))))))

(deftest timeout-and-late-reply-resolve-once
  (let [r1 (session/step (session/init #{}) [:call "slow" {} 25] 100)
        r2 (session/step (:state r1) [:tick] 124)
        r3 (session/step (:state r2) [:tick] 125)
        r4 (session/step (:state r3) [:frame (codec/reply 1 (codec/ok "late"))] 126)]
    (is (= 125 (get-in r1 [:state :pending 1 :deadline])))
    (is (= [] (:effects r2)))
    (is (= [[1 (codec/err "wire/timeout" "peer call timed out")]] (resolved r3)))
    (is (= [] (:effects r4)))
    (is (empty? (get-in r4 [:state :pending])))))

(deftest close-drains-all-pending-and-is-terminal
  (let [r1 (session/step (session/init #{}) [:call "one" {}] 0)
        r2 (session/step (:state r1) [:call "two" {}] 0)
        closed (session/step (:state r2) [:closed] 1)]
    (is (= [[1 (codec/err "wire/closed" "peer session closed")]
            [2 (codec/err "wire/closed" "peer session closed")]]
           (resolved closed)))
    (is (= :closed (get-in closed [:state :status])))
    (is (empty? (get-in closed [:state :pending])))
    (doseq [input [[:frame (codec/reply 1 (codec/ok "late"))]
                   [:frame (codec/call 3 "one" {})]
                   [:tick]
                   [:closed]]]
      (is (= [] (:effects (session/step (:state closed) input 2)))))
    (is (= [[3 (codec/err "wire/not-connected" "peer session is closed")]]
           (resolved (session/step (:state closed) [:call "three" {}] 2))))))

(deftest local-replies-are-effect-data
  (let [r (session/step (session/init #{"x"})
                        [:reply 7 (codec/err "op/failed" "no")] 0)]
    (is (= [(codec/reply 7 (codec/err "op/failed" "no"))] (sent r)))
    (is (schema/validate schema/Step r))))
