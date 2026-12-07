(ns hive-vessel.peer-wire.codec
  "Transport-neutral peer wire v1 frames over JSON-parsed data.

   Every call carries its own positive request id. A reply carries the id it
   answers, so the same frame vocabulary works in both directions and over
   any ordered byte transport. Text encoding and connection ownership belong
   to a transport driver, outside this namespace."
  (:require [hive-vessel.editor-wire.ops :as ops]))

;; SPDX-License-Identifier: MIT

(defn ok [value] (ops/ok value))

(defn err
  ([code] (ops/err code))
  ([code message] (ops/err code message)))

(defn request-id?
  "True for a usable peer request identity."
  [id]
  (and (integer? id) (pos? id)))

(defn- result-shape?
  [value]
  (and (map? value) (true? (get value "ok")) (contains? value "value")))

(defn- error-shape?
  [value]
  (and (map? value) (false? (get value "ok"))
       (map? (get value "error"))
       (string? (get-in value ["error" "code"]))))

(defn result?
  "True for a success or failure peer result envelope."
  [value]
  (or (result-shape? value) (error-shape? value)))

(defn call
  "Construct a call frame with ID, operation name and JSON parameters."
  [id op params]
  {"type" "call" "wire" 1 "id" id "op" op "params" (or params {})})

(defn reply
  "Construct a reply frame answering ID with RESULT."
  [id result]
  {"type" "reply" "wire" 1 "id" id "result" result})

(defn classify
  "Return :call, :reply or :invalid without consulting a transport."
  [frame]
  (if-not (map? frame)
    :invalid
    (let [type (get frame "type")
          wire (get frame "wire")
          id (get frame "id")
          op (get frame "op")
          params (get frame "params")
          result (get frame "result")]
      (cond
        (and (= type "call") (= wire 1) (request-id? id)
             (string? op) (pos? (count op)) (map? params))
        :call

        (and (= type "reply") (= wire 1) (request-id? id) (result? result))
        :reply

        :else :invalid))))

(defn frame-id
  "Return the request identity of a classified frame, or nil."
  [frame]
  (when-not (= :invalid (classify frame))
    (get frame "id")))

(defn operation
  "Return the operation name of a valid call frame, or nil."
  [frame]
  (when (= :call (classify frame))
    (get frame "op")))

(defn params
  "Return the parameters of a valid call frame, or nil."
  [frame]
  (when (= :call (classify frame))
    (get frame "params")))

(defn result
  "Return the result of a valid reply frame, or nil."
  [frame]
  (when (= :reply (classify frame))
    (get frame "result")))
