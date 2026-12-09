(ns hive-vessel.schema
  "Malli value objects for the vessel action contract.

   Five shapes, bottom layer of the lib:

   - Op          `{:op <qualified-keyword> ...}` -- the one unit of work. An
                 addon intent (`:carto-flow/frame`), a standard primitive
                 (`:ui/show-panel`), a dialect call (`:elisp/call`) and a
                 final native op (`:vessel/native`) are all Ops.
   - Doc         a vessel-neutral document (title + blocks) that every vessel
                 knows how to paint.
   - Target      the part of a vessel descriptor that decides translation:
                 id, dialect, advertised features.
   - Translator  data: which op it rewrites, when it applies, how.
   - Compiled    `{:ok Plan}` or `{:error Failure}`.

   These schemas are the single source for the `m/=>` contracts and for the
   synthesized tests."
  (:require [malli.core :as m]))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Scalars
;; =============================================================================

(def NonBlank [:string {:min 1}])

(def VesselId
  "Stable vessel key: :emacs, :vim, :neovim, :vscode, :web, :tmux, ..."
  :keyword)

(def Dialect
  "The native language a vessel executes. Standard dialects: :elisp,
   :vim-channel, :json, :text. Open: a new vessel may speak a new one."
  :keyword)

(def OpType :qualified-keyword)

(def Tone [:enum :plain :muted :info :success :warn :error])

(def Level [:enum :info :warn :error])

(def Face
  "Presentation role of one rendered line. Vessels map faces to their own
   styling (Emacs faces, Vim highlight groups, CSS classes)."
  [:enum :title :heading :plain :muted :info :success :warn :error
   :added :removed :hunk :code :link])

;; =============================================================================
;; Document
;; =============================================================================

(def DiffLine
  [:map
   [:line/kind [:enum :context :added :removed :hunk]]
   [:line/text :string]])

(def Block
  [:multi {:dispatch :block/type}
   [:heading [:map
              [:block/type [:= :heading]]
              [:text :string]
              [:level {:optional true} [:int {:min 1 :max 3}]]]]
   [:para [:map
           [:block/type [:= :para]]
           [:text :string]
           [:tone {:optional true} Tone]]]
   [:fields [:map
             [:block/type [:= :fields]]
             [:fields [:vector [:tuple :string :string]]]]]
   [:list [:map
           [:block/type [:= :list]]
           [:items [:vector :string]]]]
   [:code [:map
           [:block/type [:= :code]]
           [:text :string]
           [:lang {:optional true} :string]]]
   [:diff [:map
           [:block/type [:= :diff]]
           [:text {:optional true} :string]
           [:lines {:optional true} [:vector DiffLine]]]]
   [:link [:map
           [:block/type [:= :link]]
           [:text :string]
           [:file NonBlank]
           [:line {:optional true} [:int {:min 1}]]]]
   [:table [:map [:block/type [:= :table]] [:columns [:vector :string]] [:rows [:vector [:vector :string]]]]]
   [:tree [:map [:block/type [:= :tree]] [:nodes [:vector [:map [:id :string] [:label {:optional true} :string] [:children {:optional true} [:vector [:map [:id :string] [:label {:optional true} :string]]]]]]]]]
   [:sparkline [:map [:block/type [:= :sparkline]] [:values [:vector [:or :int :double]]]]]
   [:gauge [:map [:block/type [:= :gauge]] [:value [:or :int :double]] [:max [:or :int :double]]]]
   [:dag [:map [:block/type [:= :dag]] [:nodes [:vector [:map [:id :string] [:label {:optional true} :string] [:children {:optional true} [:vector [:map [:id :string] [:label {:optional true} :string]]]]]]] [:edges [:vector [:tuple :string :string]]]]]])

(def Doc
  [:map
   [:doc/title :string]
   [:doc/blocks [:vector Block]]])

(def RenderedLine
  "One painted line. `:text` never contains a newline."
  [:map
   [:text [:and :string [:fn {:error/message "no newline"}
                         #(not (re-find #"[\r\n]" %))]]]
   [:face Face]
   [:file {:optional true} NonBlank]
   [:line {:optional true} [:int {:min 1}]]])

;; =============================================================================
;; Ops
;; =============================================================================

(def Op
  "Any op. Open map: an addon intent carries whatever payload it needs."
  [:map [:op OpType]])

(def Notify
  [:map
   [:op [:= :ui/notify]]
   [:message :string]
   [:level {:optional true} Level]])

(def ShowPanel
  [:map
   [:op [:= :ui/show-panel]]
   [:panel/id NonBlank]
   [:doc Doc]])

(def ClosePanel
  [:map
   [:op [:= :ui/close-panel]]
   [:panel/id NonBlank]])

(def OpenFile
  [:map
   [:op [:= :ui/open-file]]
   [:file NonBlank]
   [:line {:optional true} [:int {:min 1}]]
   [:column {:optional true} [:int {:min 1}]]])

(def SendToTerminal
  [:map
   [:op [:= :ui/send-to-terminal]]
   [:terminal NonBlank]
   [:text :string]])

;; -----------------------------------------------------------------------------
;; Input: the vessel asks the human for one line
;; -----------------------------------------------------------------------------

(def PromptKey
  "A key in the vessel's own notation (Emacs `kbd`, a Vim {lhs}). A single
   printable character means the same key in every vessel."
  [:string {:min 1}])

(def PromptTrigger
  "Ask when the human presses KEY in the panel PANEL-ID, as often as they
   press it, instead of asking once right away."
  [:map
   [:panel/id NonBlank]
   [:key PromptKey]])

(def Prompt
  "Ask the human for one line of text. The ask never blocks the executor: the
   vessel opens its input after the op has returned (a timer, or the key of
   :prompt/trigger), queues the answer under :prompt/id, and the host drains
   the queue with :ui/take-replies. An empty answer is a cancel and is never
   queued.

   :prompt/reply-op is the op the host runs with the answer
   (`hive-vessel.prompt`); it stays on the host and never crosses the wire,
   so a vessel can only answer prompts the host asked."
  [:map
   [:op [:= :ui/prompt]]
   [:prompt/id NonBlank]
   [:prompt/text :string]
   [:prompt/reply-op Op]
   [:prompt/initial {:optional true} :string]
   [:prompt/trigger {:optional true} PromptTrigger]])

(def CancelPrompt
  "Withdraw the prompt PROMPT-ID: unbind its key and drop its queued answers."
  [:map
   [:op [:= :ui/cancel-prompt]]
   [:prompt/id NonBlank]])

(def TakeReplies
  "Drain the vessel's queue of answers. The executor's result carries them;
   `hive-vessel.prompt/read-replies` reads it whatever the dialect."
  [:map
   [:op [:= :ui/take-replies]]])

(def Reply
  "One answer: [prompt-id text]."
  [:tuple NonBlank :string])

(def output-primitives
  "Primitives every standard dialect lowers."
  #{:ui/notify :ui/show-panel :ui/close-panel :ui/open-file :ui/send-to-terminal})

(def input-primitives
  "Primitives lowered by every standard dialect that can ask the human:
   :elisp, :vim-channel, :nvim-rpc and :json. A :text vessel cannot ask, so
   these plan to {:error {:failure/reason :unsupported}} there."
  #{:ui/prompt :ui/cancel-prompt :ui/take-replies})

(def primitive-schemas
  "The standard vocabulary: `output-primitives`, lowered by every standard
   dialect, and `input-primitives`, lowered by every dialect that can ask."
  {:ui/notify          Notify
   :ui/show-panel      ShowPanel
   :ui/close-panel     ClosePanel
   :ui/open-file       OpenFile
   :ui/send-to-terminal SendToTerminal
   :ui/prompt          Prompt
   :ui/cancel-prompt   CancelPrompt
   :ui/take-replies    TakeReplies})

(def Primitive
  (into [:multi {:dispatch :op}]
        (map (fn [[k s]] [k s]))
        primitive-schemas))

(def Native
  "A fully lowered op: opaque PAYLOAD in DIALECT, ready for the vessel's
   executor."
  [:map
   [:op [:= :vessel/native]]
   [:native/dialect Dialect]
   [:native/payload :any]])

;; =============================================================================
;; Target, translators, registry
;; =============================================================================

(def Features [:set :keyword])

(def Target
  "Open map: a full vessel descriptor (with :vessel/execute!, :vessel/addon,
   ...) satisfies it."
  [:map
   [:vessel/id VesselId]
   [:vessel/dialect Dialect]
   [:vessel/features {:optional true} Features]])

(def When
  "Guard on a Target. Absent keys match anything; features must be a subset
   of what the target advertises."
  [:map
   [:vessel/id {:optional true} VesselId]
   [:vessel/dialect {:optional true} Dialect]
   [:vessel/features {:optional true} Features]])

(def Translator
  [:map
   [:translator/id OpType]
   [:translator/op OpType]
   [:translator/translate ifn?]
   [:translator/when {:optional true} When]
   [:translator/priority {:optional true} :int]
   [:translator/accepts {:optional true} :any]])

(def Registry
  [:map [:registry/translators [:vector Translator]]])

;; =============================================================================
;; Plans
;; =============================================================================

(def FailureReason
  [:enum :invalid-op :unsupported :dialect-mismatch :translator-threw
   :invalid-output :depth-exceeded :cycle :no-executor :execute-threw])

(def Failure
  [:map
   [:failure/reason FailureReason]
   [:failure/op {:optional true} :any]
   [:failure/detail {:optional true} :any]
   [:failure/attempts {:optional true} [:vector :any]]])

(def TraceStep
  [:map
   [:op OpType]
   [:translator/id OpType]
   [:depth [:int {:min 0}]]])

(def Plan
  [:map
   [:plan/ops [:vector Native]]
   [:plan/trace [:vector TraceStep]]])

(def Compiled
  [:or
   [:map [:ok Plan]]
   [:map [:error Failure]]])

(def ^:private validators
  "Compiled malli validators keyed by schema value. `m/validate` over a schema
   FORM parses and compiles it on every call, about 30x the cost of running a
   compiled validator; plan compilation validates every op it sees, so each
   schema is compiled once and reused."
  (atom {}))

(defn validator
  "The compiled validator of SCHEMA (a form or a malli schema), compiled once
   and cached."
  [schema]
  (or (get @validators schema)
      (let [compiled (m/validator schema)]
        (swap! validators assoc schema compiled)
        compiled)))

(def valid-op?
  "True iff the value is an Op."
  (m/validator Op))

(def valid-native?
  "True iff the value is a :vessel/native op."
  (m/validator Native))

(def valid-target?
  "True iff the value is a Target."
  (m/validator Target))

(defn valid?
  "True iff VALUE conforms to SCHEMA."
  [schema value]
  ((validator schema) value))

(defn explain
  [schema value]
  (m/explain schema value))
