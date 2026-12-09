(ns hive-vessel.prompt
  "The host side of :ui/prompt: which prompts are open, what each answer
   becomes, and how an executor's result reads as answers.

   The round trip, the same in every dialect that can ask:

     host                                      vessel
     (ask table prompt-op) -> table'
     dispatch! prompt-op       ------------->  asks later (timer or key),
                                               queues [id answer]
     dispatch! {:op :ui/take-replies} ------>  drains its queue
     (read-replies result)     <-------------  executor result
     (resolve-replies table' replies)
       -> {:ops [reply-op+answer ...] :table table''}

   The reply op never leaves the host: the vessel only ever sees the prompt
   id, text and trigger, and an answer naming an id the host did not ask is
   reported under :unknown, never turned into an op. A JSON client posts
   answers on its own channel (`reply-message` reads one).

   Pure except `take-replies!`, which is one dispatch!."
  (:require [clojure.string :as str]
            [hive-vessel.dispatch :as dispatch]
            [hive-vessel.schema :as s]
            [hive-vessel.wire :as wire]
            [malli.core :as m]))

;; SPDX-License-Identifier: MIT

(def Entry
  [:map
   [:reply-op s/Op]
   [:once? :boolean]])

(def Table
  "Open prompts by id."
  [:map-of s/NonBlank Entry])

(def Resolved
  [:map
   [:ops [:vector s/Op]]
   [:unknown [:vector s/Reply]]
   [:table Table]])

(def empty-table {})

(defn ask
  "TABLE with PROMPT-OP open. A prompt with a trigger stays open for every
   answer until withdrawn; one without is answered once."
  [table prompt-op]
  (assoc table (:prompt/id prompt-op)
         {:reply-op (:prompt/reply-op prompt-op)
          :once? (not (contains? prompt-op :prompt/trigger))}))

(m/=> ask [:=> [:cat Table s/Prompt] Table])

(defn withdraw
  "TABLE without the prompt ID (pair it with a :ui/cancel-prompt)."
  [table id]
  (dissoc table id))

(m/=> withdraw [:=> [:cat Table :string] Table])

(defn answer-op
  "The op an ANSWER to the prompt ID becomes: its reply op carrying the
   prompt id and the answer."
  [reply-op id answer]
  (assoc reply-op :prompt/id id :prompt/answer answer))

(defn resolve-replies
  "REPLIES ([id answer] ...) against TABLE: the ops to run, in order, the
   answers no open prompt asked for, and the table after the answered
   one-shot prompts closed."
  [table replies]
  (reduce (fn [{:keys [table] :as acc} [id answer :as reply]]
            (if-let [{:keys [reply-op once?]} (get table id)]
              (cond-> (update acc :ops conj (answer-op reply-op id answer))
                once? (update :table dissoc id))
              (update acc :unknown conj reply)))
          {:ops [] :unknown [] :table table}
          replies))

(m/=> resolve-replies [:=> [:cat Table [:sequential s/Reply]] Resolved])

;; =============================================================================
;; Reading answers back
;; =============================================================================

(defn- base64-decode [^String b64]
  #?(:clj (String. (.decode (java.util.Base64/getDecoder) b64) "UTF-8")
     :cljs (let [bin (js/atob b64)
                 bytes (js/Uint8Array. (.-length bin))]
             (dotimes [i (.-length bin)] (aset bytes i (.charCodeAt bin i)))
             (.decode (js/TextDecoder. "utf-8") bytes))))

(defn- unquote-printed
  "S without the quotes an Elisp printer puts around a string value."
  [s]
  (let [s (str/trim s)]
    (if (and (>= (count s) 2) (str/starts-with? s "\"") (str/ends-with? s "\""))
      (subs s 1 (dec (count s)))
      s)))

(defn- reply? [x]
  (and (sequential? x) (= 2 (count x))
       (string? (first x)) (not (str/blank? (first x)))
       (string? (second x))))

(defn- decode-text
  "A textual drain result as data: JSON text (a Vim channel reply read raw)
   or the printed base64 JSON an Elisp eval returns."
  [s]
  (let [t (str/trim s)]
    (cond
      (str/starts-with? t "[") (wire/read-json t)
      :else (let [b64 (unquote-printed t)]
              (if (str/blank? b64) [] (wire/read-json (base64-decode b64)))))))

(defn read-replies
  "The answers an executor returned for :ui/take-replies, whatever the
   dialect: a vector of [id answer] pairs (the editor-wire hub, Neovim), the
   same as raw JSON text (the vim-channel executor) or the printed base64
   JSON an Elisp eval returns. Anything else, or anything malformed, reads
   as no answers: draining must never throw into a host's loop."
  [result]
  (try
    (let [data (if (string? result) (decode-text result) result)]
      (if (sequential? data) (filterv reply? (map vec data)) []))
    (catch #?(:clj Throwable :cljs :default) _ [])))

(m/=> read-replies [:=> [:cat :any] [:vector s/Reply]])

(defn reply-message
  "One answer a JSON client posted, {\"op\" \"ui/reply\" \"prompt/id\" id
   \"answer\" text} as data or JSON text, as [id answer]; nil otherwise."
  [msg]
  (let [msg (try (if (string? msg) (wire/read-json msg) msg)
                 (catch #?(:clj Throwable :cljs :default) _ nil))
        r (when (and (map? msg) (= "ui/reply" (get msg "op")))
            [(get msg "prompt/id") (get msg "answer")])]
    (when (reply? r) r)))

(m/=> reply-message [:=> [:cat :any] [:maybe s/Reply]])

(defn take-replies!
  "Drain TARGET's answers and resolve them against TABLE:
   {:ops :unknown :table} as `resolve-replies`, or {:error failure} when the
   drain could not be compiled or executed (a :text vessel answers
   :unsupported). The caller runs :ops and keeps :table."
  [registry target table]
  (let [r (dispatch/dispatch! registry target {:op :ui/take-replies})]
    (if-let [p (:ok r)]
      (resolve-replies table (into [] (mapcat read-replies) (:plan/results p)))
      r)))
