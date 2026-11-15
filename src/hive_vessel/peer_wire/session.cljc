(ns hive-vessel.peer-wire.session
  "Symmetric, transport-neutral peer session state machine. Pure.

   (step state input now) -> {:state state' :effects [effect ...]}
   Inputs:  [:frame frame] [:call op params] [:call op params timeout-ms]
            [:reply request-id result] [:tick] [:closed]
   Effects: [:send frame] [:resolve request-id result]
            [:invoke request-id op params]

   Both peers use this same machine. Incoming calls are limited to the local
   operation set; every outgoing call uses the shared editor-wire pending
   table. No handler, socket, channel, connection or authentication is owned
   here. A driver performs :invoke and returns the result with :reply."
  (:require [hive-vessel.editor-wire.pending :as pending]
            [hive-vessel.peer-wire.codec :as codec]))

;; SPDX-License-Identifier: MIT

(def default-timeout-ms 5000)

(defn init
  "Fresh ready session supporting local OPERATIONS. OPTIONS may contain
   :default-timeout-ms; authentication and session establishment are the
   future transport driver's responsibility."
  ([operations] (init operations {}))
  ([operations options]
   {:status :ready
    :next-request 1
    :pending {}
    :operations (set operations)
    :default-timeout-ms (or (:default-timeout-ms options) default-timeout-ms)}))

(defn- emit [state effects] {:state state :effects (vec effects)})

(defn- error [code message] (codec/err code message))

(defn- on-call
  [state op params timeout-ms now]
  (let [request-id (:next-request state)]
    (if (= :closed (:status state))
      (assoc (emit state [[:resolve request-id (error "wire/not-connected"
                                                    "peer session is closed")]])
             :request-id request-id)
      (assoc (emit (-> state
                       (update :next-request inc)
                       (update :pending pending/add request-id op (+ now timeout-ms)))
                   [[:send (codec/call request-id op params)]])
             :request-id request-id))))

(defn- on-invoke
  [state frame]
  (let [request-id (codec/frame-id frame)
        op (codec/operation frame)
        params (codec/params frame)]
    (if (= :closed (:status state))
      (emit state [])
      (if (contains? (:operations state) op)
        (emit state [[:invoke request-id op params]])
        (emit state [[:send (codec/reply request-id
                                         (error "wire/unknown-op"
                                                (str "unsupported peer operation: " op)))]])))))

(defn- on-reply
  [state frame]
  (if (= :closed (:status state))
    (emit state [])
    (let [request-id (codec/frame-id frame)
          [table entry] (pending/settle (:pending state) request-id)]
      (if entry
        (emit (assoc state :pending table)
              [[:resolve request-id (codec/result frame)]])
        ;; Unknown and late replies are harmless: their request was already
        ;; settled, expired or drained, and must never resolve twice.
        (emit state [])))))

(defn- on-frame
  [state frame]
  (case (codec/classify frame)
    :call (on-invoke state frame)
    :reply (on-reply state frame)
    (emit state [])))

(defn- on-local-reply
  [state request-id result]
  (if (= :closed (:status state))
    (emit state [])
    (if (and (codec/request-id? request-id) (codec/result? result))
      (emit state [[:send (codec/reply request-id result)]])
      (emit state []))))

(defn- on-tick
  [state now]
  (let [[table ids] (pending/expire (:pending state) now)]
    (emit (assoc state :pending table)
          (map (fn [id]
                 [:resolve id (error "wire/timeout" "peer call timed out")])
               ids))))

(defn- close-all
  [state]
  (let [[table ids] (pending/drain (:pending state))]
    (emit (assoc state :status :closed :pending table)
          (map (fn [id]
                 [:resolve id (error "wire/closed" "peer session closed")])
               ids))))

(defn step
  "Advance STATE by INPUT at NOW (monotonic milliseconds)."
  [state input now]
  (case (first input)
    :frame (on-frame state (second input))
    :call (on-call state (nth input 1) (nth input 2 {})
                   (nth input 3 (:default-timeout-ms state)) now)
    :reply (on-local-reply state (nth input 1) (nth input 2))
    :tick (on-tick state now)
    :closed (if (= :closed (:status state))
              (emit state [])
              (close-all state))))
