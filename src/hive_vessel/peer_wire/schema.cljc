(ns hive-vessel.peer-wire.schema
  "Malli contracts for peer wire v1 values and pure session transitions."
  (:require [malli.core :as m]))

;; SPDX-License-Identifier: MIT

(def RequestId [:int {:min 1}])
(def OpName [:string {:min 1}])
(def Params [:map-of :string :any])

(def OkResult
  [:map ["ok" [:= true]] ["value" :any]])

(def ErrResult
  [:map
   ["ok" [:= false]]
   ["error" [:map ["code" :string] ["message" {:optional true} :string]]]])

(def Result [:or OkResult ErrResult])

(def CallFrame
  [:map
   ["type" [:= "call"]]
   ["wire" [:= 1]]
   ["id" RequestId]
   ["op" OpName]
   ["params" Params]])

(def ReplyFrame
  [:map
   ["type" [:= "reply"]]
   ["wire" [:= 1]]
   ["id" RequestId]
   ["result" Result]])

(def Frame [:or CallFrame ReplyFrame])
(def FrameKind [:enum :call :reply :invalid])

(def Pending
  [:map {:closed true}
   [:op OpName]
   [:deadline :int]])

(def SessionStatus [:enum :ready :closed])

(def SessionState
  [:map {:closed true}
   [:status SessionStatus]
   [:next-request RequestId]
   [:pending [:map-of RequestId Pending]]
   [:operations [:set OpName]]
   [:default-timeout-ms [:int {:min 1}]]])

(def Effect
  [:multi {:dispatch first}
   [:send [:tuple [:= :send] Frame]]
   [:resolve [:tuple [:= :resolve] RequestId Result]]
   [:invoke [:tuple [:= :invoke] RequestId OpName Params]]])

(def Step
  [:map {:closed true}
   [:state SessionState]
   [:effects [:vector Effect]]
   [:request-id {:optional true} RequestId]])

(defn validate [schema value] (m/validate schema value))
(defn explain [schema value] (m/explain schema value))
