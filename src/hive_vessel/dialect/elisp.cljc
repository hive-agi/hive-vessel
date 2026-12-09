(ns hive-vessel.dialect.elisp
  "The :elisp dialect: Emacs Lisp source strings, executed by any executor
   that evaluates a form in a running Emacs (emacsclient, a CIDER bridge,
   hive-emacs's eval port).

   Standard primitives lower to self-contained forms using only built-in
   Emacs functions, so a bare Emacs can paint a panel with no package loaded.

   Dialect call: `{:op :elisp/call :fn \"flow-ingest\" :args [data ...]}` --
   the typed escape hatch for addons that ship their own Elisp. Arguments are
   quoted data (maps become alists with symbol keys), never spliced code."
  (:require [clojure.string :as str]
            [hive-vessel.doc :as doc]
            [hive-vessel.schema :as s]
            [malli.core :as m]))

;; SPDX-License-Identifier: MIT

(def dialect :elisp)

;; =============================================================================
;; Literals
;; =============================================================================

(defn- char-code [c] #?(:clj (int c) :cljs (.charCodeAt c 0)))

(defn- hex4 [n]
  (let [h #?(:clj (Integer/toHexString n) :cljs (.toString n 16))]
    (subs (str "0000" h) (count h))))

(defn string-literal
  "S as an Elisp string literal that reads back to S."
  [s]
  (str "\""
       (apply str (map (fn [c]
                         (let [code (char-code c)]
                           (cond
                             (= c \") "\\\""
                             (= c \\) "\\\\"
                             (= code 10) "\\n"
                             (= code 9) "\\t"
                             (or (< code 0x20) (= code 0x7f)) (str "\\u" (hex4 code))
                             :else (str c))))
                       s))
       "\""))

(def ^:private symbol-safe #"[A-Za-z0-9\-_/+*=<>!$%&^~]")

(defn symbol-literal
  "NAME as an Elisp symbol literal that reads back to the symbol named NAME."
  [name]
  (cond
    (= "" name) "##"
    :else
    (let [escaped (apply str (map (fn [c]
                                    (let [c (str c)]
                                      (if (re-matches symbol-safe c) c (str "\\" c))))
                                  name))]
      (if (re-matches #"[-+]?[0-9]*\.?[0-9]+(e[-+]?[0-9]+)?|[-+]?[0-9]+\.?" escaped)
        (str "\\" escaped)
        escaped))))

(defn- key-name [k]
  (cond
    (keyword? k) (if-let [n (namespace k)] (str n "/" (name k)) (name k))
    (string? k) k
    :else (str k)))

(defn- number-literal [n]
  #?(:clj (cond
            (integer? n) (str n)
            (ratio? n) (number-literal (double n))
            (or (Double/isNaN (double n)) (Double/isInfinite (double n))) "nil"
            :else (str/lower-case (str (double n))))
     :cljs (if (js/isFinite n) (str n) "nil")))

(defn data-literal
  "X as an unquoted Elisp data literal: maps become alists keyed by symbols,
   sequences become lists, keywords become strings, false and nil become nil.
   Quote the result (`'`) at the call site."
  [x]
  (cond
    (nil? x) "nil"
    (true? x) "t"
    (false? x) "nil"
    (string? x) (string-literal x)
    (keyword? x) (string-literal (key-name x))
    (symbol? x) (string-literal (str x))
    (number? x) (number-literal x)
    (map? x) (str "(" (str/join " " (map (fn [[k v]]
                                            (str "(" (symbol-literal (key-name k)) " . " (data-literal v) ")"))
                                          x))
                  ")")
    (or (sequential? x) (set? x)) (str "(" (str/join " " (map data-literal x)) ")")
    :else (string-literal (str x))))

;; =============================================================================
;; Primitive lowering
;; =============================================================================

(defn native [code] {:op :vessel/native :native/dialect dialect :native/payload code})

(def face->elisp
  {:title "'(:inherit bold :height 1.2)"
   :heading "'bold"
   :plain nil
   :muted "'shadow"
   :info "'font-lock-function-name-face"
   :success "'success"
   :warn "'warning"
   :error "'error"
   :added "'diff-added"
   :removed "'diff-removed"
   :hunk "'diff-hunk-header"
   :code "'font-lock-constant-face"
   :link "'link"})

(defn panel-buffer-name [panel-id] (str "*hive:" panel-id "*"))

(defn- goto-form [file line column other-window?]
  (str "(progn (" (if other-window? "find-file-other-window" "find-file") " " (string-literal file) ")"
       " (goto-char (point-min))"
       (when line (str " (forward-line " (dec line) ")"))
       (when column (str " (move-to-column " (dec column) ")"))
       " (buffer-name))"))

(defn- line-form [{:keys [text face file line]}]
  (if file
    (str "(insert-text-button " (string-literal text)
         " 'follow-link t 'action (lambda (_button) " (goto-form file line nil true) "))"
         " (insert \"\\n\")")
    (if-let [f (face->elisp face)]
      (str "(insert (propertize " (string-literal text) " 'face " f ") \"\\n\")")
      (str "(insert " (string-literal text) " \"\\n\")"))))

(def panel-key-var
  "Buffer-local Elisp variable holding the key of what a panel buffer shows.
   A panel is repainted only when its key changes, so an unchanged redraw
   costs nothing and never disturbs point, scroll or window layout."
  "hive-vessel--panel-key")

(def suppress-popup-var
  "Elisp variable that suppresses `display-buffer' on panel repaints.
   When bound and non-nil, panel buffers still update in the background without
   popping up a window when no window already shows them:
   - `t` suppresses every panel buffer
   - a regexp string suppresses panel buffers whose name matches it
   - a function is called with the buffer object; non-nil suppresses
   Unbound or nil preserves the default pop-up behavior in a bare Emacs."
  "hive-vessel-suppress-popup")

(defn- string-hash
  "Java's String.hashCode over UTF-16 units, the same int on JVM and JS.
   `clojure.core/hash` is not: numbers hash differently per platform, so a
   key built on it made the cljc goldens disagree between the two halves."
  [^String s]
  #?(:clj  (.hashCode s)
     :cljs (loop [i 0 h 0]
             (if (< i (.-length s))
               (recur (inc i) (bit-or (+ (js/Math.imul 31 h) (.charCodeAt s i)) 0))
               h))))

(defn panel-key
  "A content key for rendered LINES. Two renders with the same key paint the
   same buffer; text, face and link target all count, so a face-only change
   still repaints. Portable: the JVM and ClojureScript agree on every key."
  [lines]
  (str (count lines) ":" (string-hash (pr-str (mapv (juxt :text :face :file :line) lines)))))

(defn show-panel-code [{:keys [doc] panel-id :panel/id}]
  (let [lines (doc/render-lines doc)
        key (panel-key lines)]
    (str "(let ((buf (get-buffer-create " (string-literal (panel-buffer-name panel-id)) ")))"
         " (require 'diff-mode nil t)"
         " (with-current-buffer buf"
         " (unless (derived-mode-p 'special-mode) (special-mode))"
         " (unless (and (local-variable-p '" panel-key-var ")"
         " (equal " (string-literal key) " (symbol-value '" panel-key-var ")))"
         " (let* ((inhibit-read-only t)"
         " (inhibit-redisplay t)"
         " (marks (mapcar (lambda (w) (list w (window-start w) (window-point w)))"
         " (get-buffer-window-list buf nil t)))"
         " (opoint (point))"
         " (tail (and (> (point-max) 1) (>= (point) (point-max)))))"
         " (erase-buffer) "
         (str/join " " (map line-form lines))
         " (set (make-local-variable '" panel-key-var ") " (string-literal key) ")"
         " (goto-char (if tail (point-max) (min opoint (point-max))))"
         " (dolist (m marks)"
         " (when (window-live-p (car m))"
         " (set-window-start (car m) (min (nth 1 m) (point-max)) t)"
         " (set-window-point (car m) (if tail (point-max) (min (nth 2 m) (point-max)))))))))"
         " (unless (or noninteractive (get-buffer-window buf t)"
         " (and (boundp '" suppress-popup-var ")"
         " (let ((s " suppress-popup-var "))"
         " (cond ((functionp s) (funcall s buf))"
         " ((stringp s) (string-match-p s (buffer-name buf)))"
         " (t s)))))"
         " (display-buffer buf))"
         " (buffer-name buf))")))

(defn notify-code [{:keys [message level]}]
  (case (or level :info)
    :info (str "(message \"%s\" " (string-literal message) ")")
    :warn (str "(display-warning 'hive " (string-literal message) " :warning)")
    :error (str "(display-warning 'hive " (string-literal message) " :error)")))

(defn close-panel-code [{panel-id :panel/id}]
  (str "(let ((buf (get-buffer " (string-literal (panel-buffer-name panel-id)) ")))"
       " (when buf (quit-windows-on buf t) (when (buffer-live-p buf) (kill-buffer buf)) t))"))

(defn open-file-code [{:keys [file line column]}]
  (goto-form file line column false))

(defn send-to-terminal-code [{:keys [terminal text]}]
  (str "(let* ((buf (or (get-buffer " (string-literal terminal) ") (error \"no terminal buffer %s\" " (string-literal terminal) ")))"
       " (text " (string-literal text) "))"
       " (with-current-buffer buf"
       " (cond ((and (derived-mode-p 'vterm-mode) (fboundp 'vterm-send-string)) (vterm-send-string text))"
       " ((derived-mode-p 'term-mode) (term-send-raw-string text))"
       " (t (process-send-string (get-buffer-process buf) text))))"
       " t)"))

(defn call-code [{f :fn args :args}]
  (str "(" (symbol-literal f)
       (apply str (map (fn [a] (str " '" (data-literal a))) args))
       ")"))

;; =============================================================================
;; Input: :ui/prompt, :ui/cancel-prompt, :ui/take-replies
;; =============================================================================
;;
;; A prompt opened INSIDE an emacsclient eval blocks emacsclient until the
;; human answers (measured, hive-emacs decision 20260913114044-29110ec1), so no
;; payload here ever reads input itself. A prompt without a trigger is asked
;; from a zero-delay timer, after the eval has returned; a triggered prompt
;; binds its key in the panel buffer, and the key is a command the human
;; runs. The answer is queued in `hive-vessel--replies` and handed to every
;; function on `hive-vessel-reply-functions`; :ui/take-replies drains the
;; queue as base64 of UTF-8 JSON, so its printed value survives any eval
;; port's printing unchanged.

(def replies-var "hive-vessel--replies")

(def reply-hook-var
  "Abnormal hook run with (PROMPT-ID ANSWER) for every answer, for a host
   that wants a push route besides draining with :ui/take-replies."
  "hive-vessel-reply-functions")

(def ^:private prompt-prelude
  (str "(require 'seq)"
       " (defvar " replies-var " nil)"
       " (defvar " reply-hook-var " nil)"
       " (defvar hive-vessel--prompt-map nil)"
       " (defvar hive-vessel--prompt-keys nil)"
       " (defun hive-vessel--ask (id text initial)"
       " (let ((answer (condition-case nil (read-string text initial) (quit nil))))"
       " (when (and (stringp answer) (not (string= answer \"\")))"
       " (setq " replies-var " (cons (cons id answer) " replies-var "))"
       " (run-hook-with-args '" reply-hook-var " id answer))"
       " answer))"))

(defn- ask-form [id text initial]
  (str "(hive-vessel--ask " (string-literal id) " " (string-literal text) " "
       (string-literal (or initial "")) ")"))

(defn prompt-code
  "Ask now from a timer, or bind the trigger key in its panel buffer."
  [{id :prompt/id text :prompt/text initial :prompt/initial trigger :prompt/trigger}]
  (if-let [{panel-id :panel/id key :key} trigger]
    (str "(progn " prompt-prelude
         " (let ((buf (get-buffer-create " (string-literal (panel-buffer-name panel-id)) ")))"
         " (with-current-buffer buf"
         " (unless (derived-mode-p 'special-mode) (special-mode))"
         " (unless (local-variable-p 'hive-vessel--prompt-map)"
         " (set (make-local-variable 'hive-vessel--prompt-map)"
         " (let ((m (make-sparse-keymap))) (set-keymap-parent m (current-local-map)) m))"
         " (use-local-map hive-vessel--prompt-map))"
         " (define-key hive-vessel--prompt-map (kbd " (string-literal key) ")"
         " (lambda () (interactive) " (ask-form id text initial) "))"
         " (set (make-local-variable 'hive-vessel--prompt-keys)"
         " (cons (cons " (string-literal id) " " (string-literal key) ")"
         " (assoc-delete-all " (string-literal id) " (copy-sequence hive-vessel--prompt-keys)))))"
         " " (string-literal id) "))")
    (str "(progn " prompt-prelude
         " (run-at-time 0 nil #'hive-vessel--ask " (string-literal id) " "
         (string-literal text) " " (string-literal (or initial "")) ")"
         " " (string-literal id) ")")))

(defn cancel-prompt-code
  "Unbind the prompt's key in every buffer and drop its queued answers."
  [{id :prompt/id}]
  (str "(progn " prompt-prelude
       " (setq " replies-var " (seq-remove (lambda (r) (equal (car r) " (string-literal id) ")) " replies-var "))"
       " (dolist (buf (buffer-list))"
       " (with-current-buffer buf"
       " (let ((k (assoc " (string-literal id) " hive-vessel--prompt-keys)))"
       " (when (and k (keymapp hive-vessel--prompt-map))"
       " (define-key hive-vessel--prompt-map (kbd (cdr k)) nil)"
       " (setq hive-vessel--prompt-keys (assoc-delete-all " (string-literal id)
       " (copy-sequence hive-vessel--prompt-keys)))))))"
       " t)"))

(defn take-replies-code
  "Drain the queue, oldest first: base64 of the UTF-8 JSON [[id, answer] ...]."
  [_op]
  (str "(progn " prompt-prelude
       " (require 'json)"
       " (let ((r (reverse " replies-var ")))"
       " (setq " replies-var " nil)"
       " (base64-encode-string (encode-coding-string"
       " (json-encode (vconcat (mapcar (lambda (x) (vector (car x) (cdr x))) r)))"
       " 'utf-8) t)))"))

(def Code
  "An :elisp native payload: one self-contained form as source text."
  [:string {:min 1}])

(m/=> prompt-code [:=> [:cat s/Prompt] Code])
(m/=> cancel-prompt-code [:=> [:cat s/CancelPrompt] Code])
(m/=> take-replies-code [:=> [:cat s/TakeReplies] Code])

(def Call
  "The :elisp/call dialect call: a named function applied to quoted data."
  [:map [:op [:= :elisp/call]] [:fn s/NonBlank] [:args {:optional true} [:sequential :any]]])

(m/=> notify-code [:=> [:cat s/Notify] Code])
(m/=> show-panel-code [:=> [:cat s/ShowPanel] Code])
(m/=> close-panel-code [:=> [:cat s/ClosePanel] Code])
(m/=> open-file-code [:=> [:cat s/OpenFile] Code])
(m/=> send-to-terminal-code [:=> [:cat s/SendToTerminal] Code])
(m/=> call-code [:=> [:cat Call] Code])

(def ^:private when-elisp {:vessel/dialect dialect})

(defn- lowering [op f]
  {:translator/id (keyword "hive-vessel.elisp" (name op))
   :translator/op op
   :translator/when when-elisp
   :translator/translate (fn [o _target] (native (f o)))})

(def translators
  ;; Each lowering is reached through its var at call time, never captured.
  [(lowering :ui/notify #(notify-code %))
   (lowering :ui/show-panel #(show-panel-code %))
   (lowering :ui/close-panel #(close-panel-code %))
   (lowering :ui/open-file #(open-file-code %))
   (lowering :ui/send-to-terminal #(send-to-terminal-code %))
   (lowering :ui/prompt #(prompt-code %))
   (lowering :ui/cancel-prompt #(cancel-prompt-code %))
   (lowering :ui/take-replies #(take-replies-code %))
   (assoc (lowering :elisp/call #(call-code %))
          :translator/accepts [:map [:fn [:string {:min 1}]] [:args {:optional true} [:sequential :any]]])])
