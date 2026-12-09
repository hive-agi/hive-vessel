(ns hive-vessel.executor-integration-test
  "Live executors: a private Emacs daemon driven through emacsclient, and a
   headless Vim that connects back to the channel server. One op batch,
   dispatched unchanged to both."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-vessel.core :as v]
            [hive-vessel.dialect.elisp :as elisp]
            [hive-vessel.doc :as d]
            [hive-vessel.executor.emacsclient :as ec]
            [hive-vessel.executor.vim-channel :as vc]
            [hive-vessel.prompt :as p]
            [hive-vessel.wire :as wire]
            [hive-vessel.editor-wire.server :as server]
            [hive-vessel.editor-wire.executor :as executor]
            [hive-vessel.editor-wire.hub :as hub]
            [hive-vessel.editor-wire.transport :as transport])
  (:import (java.io File)
           (java.util.concurrent TimeUnit)
[java.nio.file Files]))

;; SPDX-License-Identifier: MIT

(def panel-doc
  (d/doc "Carto Flow #7"
         (d/para "apply write-form" :info)
         (d/diff "-(old)\n+(new)")
         (d/link "src/a.clj" "src/a.clj" 3)))

(def ops
  [{:op :ui/show-panel :panel/id "live" :doc panel-doc}
   {:op :ui/notify :message "frame 7 applied"}])

(defn- expected-lines [] (mapv :text (d/render-lines panel-doc)))

(deftest ^:integration emacs-daemon-over-emacsclient
  (let [socket (str "hive-vessel-test-" (System/currentTimeMillis))
        daemon (.start (ProcessBuilder. ["emacs" "-Q" (str "--fg-daemon=" socket)]))
        opts {:socket-name socket}]
    (try
      (loop [tries 50]
        (when (and (pos? tries)
                   (not (try (ec/eval-elisp opts "t") (catch Exception _ nil))))
          (Thread/sleep 200)
          (recur (dec tries))))
      (let [r (v/dispatch! (v/standard-registry) (ec/target opts) ops)]
        (is (:ok r) (pr-str r))
        (is (= "\"*hive:live*\"" (first (get-in r [:ok :plan/results])))))
      (is (= "t"
             (ec/eval-elisp opts (str "(with-current-buffer \"*hive:live*\" (string= (buffer-substring-no-properties (point-min) (point-max)) "
                                      (elisp/string-literal (str (str/join "\n" (expected-lines)) "\n"))
                                      "))"))))
      (is (= "\"diff-added\""
             (ec/eval-elisp opts "(with-current-buffer \"*hive:live*\" (goto-char (point-min)) (search-forward \"+(new)\") (format \"%s\" (get-text-property (match-beginning 0) 'face)))")))
      (testing "hive-vessel-suppress-popup skips display-buffer while still updating buffer content"
        ;; Install a spy on display-buffer so we observe calls even in a headless daemon.
        (ec/eval-elisp opts
                       "(progn (defvar hv-test--displayed nil)
                               (advice-add 'display-buffer :before
                                           (lambda (buf &rest _) (push (buffer-name (get-buffer buf)) hv-test--displayed)))
                               t)")
        (let [dispatch-panel! (fn [id text]
                                (v/dispatch! (v/standard-registry) (ec/target opts)
                                             [{:op :ui/show-panel :panel/id id
                                               :doc (d/doc "Popup test" (d/para text))}]))]
          (testing "t suppresses all panels"
            (ec/eval-elisp opts "(progn (setq hv-test--displayed nil hive-vessel-suppress-popup t) t)")
            (is (:ok (dispatch-panel! "olympus/tab-1" "silent-t")))
            (is (= "nil" (ec/eval-elisp opts "hv-test--displayed")))
            (is (= "t" (ec/eval-elisp opts "(with-current-buffer \"*hive:olympus/tab-1*\" (string-match-p \"silent-t\" (buffer-string)) t)"))))
          (testing "regexp suppresses matching panels only"
            (ec/eval-elisp opts "(progn (setq hv-test--displayed nil hive-vessel-suppress-popup \"^\\\\*hive:olympus/\") t)")
            (is (:ok (dispatch-panel! "olympus/operator" "silent-re")))
            (is (= "nil" (ec/eval-elisp opts "hv-test--displayed")))
            (is (:ok (dispatch-panel! "other/panel" "loud-re")))
            (is (= "(\"*hive:other/panel*\")" (ec/eval-elisp opts "hv-test--displayed"))))
          (testing "predicate function suppresses when returning non-nil"
            (ec/eval-elisp opts "(progn (setq hv-test--displayed nil hive-vessel-suppress-popup (lambda (b) (string-prefix-p \"*hive:olympus/\" (buffer-name b)))) t)")
            (is (:ok (dispatch-panel! "olympus/tab-2" "silent-fn")))
            (is (= "nil" (ec/eval-elisp opts "hv-test--displayed")))
            (is (:ok (dispatch-panel! "other/panel-2" "loud-fn")))
            (is (= "(\"*hive:other/panel-2*\")" (ec/eval-elisp opts "hv-test--displayed"))))
          (testing "nil restores display-buffer"
            (ec/eval-elisp opts "(progn (setq hv-test--displayed nil hive-vessel-suppress-popup nil) t)")
            (is (:ok (dispatch-panel! "olympus/tab-3" "loud-nil")))
            (is (= "(\"*hive:olympus/tab-3*\")" (ec/eval-elisp opts "hv-test--displayed"))))))
      (finally
        (try (ec/eval-elisp opts "(kill-emacs)") (catch Exception _ nil))
        (.waitFor daemon 10 TimeUnit/SECONDS)
        (.destroyForcibly daemon)))))

(deftest ^:integration emacs-asks-without-blocking-and-answers-come-back-as-ops
  (let [socket (str "hive-vessel-prompt-" (System/currentTimeMillis))
        daemon (.start (ProcessBuilder. ["emacs" "-Q" (str "--fg-daemon=" socket)]))
        opts {:socket-name socket :timeout-ms 5000}
        target (ec/target opts)
        reg (v/standard-registry)
        say {:op :ui/prompt :prompt/id "olympus/say" :prompt/text "Say: "
             :prompt/reply-op {:op :olympus/say :agent-id "ling-1"}
             :prompt/trigger {:panel/id "olympus/flow" :key "s"}}
        once {:op :ui/prompt :prompt/id "q1" :prompt/text "Name? "
              :prompt/reply-op {:op :demo/named}}]
    (try
      (loop [tries 50]
        (when (and (pos? tries)
                   (not (try (ec/eval-elisp opts "t") (catch Exception _ nil))))
          (Thread/sleep 200)
          (recur (dec tries))))
      ;; The human: every minibuffer read answers the next queued line.
      (ec/eval-elisp opts (str "(progn (defvar hv-test--answers nil)"
                               " (advice-add 'read-string :override"
                               " (lambda (&rest _) (or (pop hv-test--answers) \"\"))) t)"))
      (is (:ok (v/dispatch! reg target [{:op :ui/show-panel :panel/id "olympus/flow"
                                         :doc (d/doc "flow" (d/para "turn 1"))}
                                        say]))
          "the triggered prompt returns at once: nothing is read inside the eval")
      (testing "the key is bound in the panel buffer, over special-mode's own keys"
        (is (= "t" (ec/eval-elisp opts "(with-current-buffer \"*hive:olympus/flow*\" (and (functionp (local-key-binding (kbd \"s\"))) (eq (key-binding (kbd \"q\")) 'quit-window)))"))))
      (testing "a repaint keeps the binding"
        (is (:ok (v/dispatch! reg target {:op :ui/show-panel :panel/id "olympus/flow"
                                          :doc (d/doc "flow" (d/para "turn 2"))})))
        (is (= "t" (ec/eval-elisp opts "(with-current-buffer \"*hive:olympus/flow*\" (functionp (local-key-binding (kbd \"s\"))))"))))
      (testing "pressing the key twice queues two answers; an empty answer is a cancel"
        (ec/eval-elisp opts (str "(progn (setq hv-test--answers (list \"stop and report\" \"\" \"olá \\\"x\\\"\"))"
                                 " (with-current-buffer \"*hive:olympus/flow*\""
                                 " (dotimes (_ 3) (call-interactively (key-binding (kbd \"s\"))))) t)"))
        (let [r (p/take-replies! reg target (p/ask p/empty-table say))]
          (is (= [{:op :olympus/say :agent-id "ling-1" :prompt/id "olympus/say" :prompt/answer "stop and report"}
                  {:op :olympus/say :agent-id "ling-1" :prompt/id "olympus/say" :prompt/answer "olá \"x\""}]
                 (:ops r)))
          (is (= [] (:unknown r))))
        (is (= [] (:ops (p/take-replies! reg target (p/ask p/empty-table say)))) "the drain emptied the queue"))
      (testing "a prompt without a trigger is asked from a timer, after the eval returned"
        (ec/eval-elisp opts "(progn (setq hv-test--answers (list \"ana\")) t)")
        (is (:ok (v/dispatch! reg target once)))
        (Thread/sleep 300)
        (is (= [{:op :demo/named :prompt/id "q1" :prompt/answer "ana"}]
               (:ops (p/take-replies! reg target (p/ask p/empty-table once))))))
      (testing "the reply hook sees every answer"
        (ec/eval-elisp opts (str "(progn (defvar hv-test--hooked nil)"
                                 " (add-hook 'hive-vessel-reply-functions (lambda (id a) (push (list id a) hv-test--hooked)))"
                                 " (setq hv-test--answers (list \"hooked\"))"
                                 " (with-current-buffer \"*hive:olympus/flow*\" (call-interactively (key-binding (kbd \"s\")))) t)"))
        (is (= "((\"olympus/say\" \"hooked\"))" (ec/eval-elisp opts "hv-test--hooked"))))
      (testing "cancel unbinds the key and drops what was queued"
        (is (:ok (v/dispatch! reg target {:op :ui/cancel-prompt :prompt/id "olympus/say"})))
        (is (= "nil" (ec/eval-elisp opts "(with-current-buffer \"*hive:olympus/flow*\" (functionp (local-key-binding (kbd \"s\"))))")))
        (is (= [] (p/read-replies (first (get-in (v/dispatch! reg target {:op :ui/take-replies}) [:ok :plan/results]))))))
      (finally
        (try (ec/eval-elisp opts "(kill-emacs)") (catch Exception _ nil))
        (.waitFor daemon 10 TimeUnit/SECONDS)
        (.destroyForcibly daemon)))))

(defn- vim-script
  "A headless Vim session loading the bundled plugin, running CONNECT (an Ex
   line) and sleeping until hive sets g:hive_vessel_test_done."
  [connect & settings]
  (let [rtp (.getPath (io/file "resources/hive-vessel/vim"))]
    (doto (File/createTempFile "hive-vessel" ".vim") .deleteOnExit
      (spit (str "set nocompatible\n"
                 "let &rtp = " (wire/write-json rtp) " . ',' . &rtp\n"
                 "let g:hive_vessel_headless = 1\n"
                 "let g:hive_vessel_autoconnect = 0\n"
                 (str/join "" (map #(str % "\n") settings))
                 "runtime plugin/hive_vessel.vim\n"
                 connect "\n"
                 "let s:n = 0\n"
                 "while !get(g:, 'hive_vessel_test_done', 0) && s:n < 300\n"
                 "  sleep 50m\n"
                 "  let s:n += 1\n"
                 "endwhile\n"
                 "qall!\n")))))

(defn- start-vim! ^Process [^File script]
  (.start (ProcessBuilder. ["vim" "-N" "-u" "NONE" "-i" "NONE" "-n" "-es" "-S" (.getPath script)])))

(deftest ^:integration vim-connects-and-is-driven-over-its-channel
  (let [server (vc/start!)
        script (vim-script (str "HiveVesselConnect 127.0.0.1:" (:port server)))
        vim (start-vim! script)]
    (try
      (vc/await-vim! server 15000)
      (let [target (vc/target server)
            reg (v/standard-registry)
            r (v/dispatch! reg target ops)]
        (is (:ok r) (pr-str r))
        (testing "the reply to a call carries Vim's return value"
          (is (= (wire/write-json (expected-lines))
                 (vc/send-command! server ["call" "hive_vessel#panel_lines" ["live"]] 5000))))
        (testing "an addon's own Vim script is a dialect call away"
          (is (:ok (v/dispatch! reg target {:op :vim/ex :command "let g:hive_vessel_test_done = 1"})))))
      (is (.waitFor vim 20 TimeUnit/SECONDS) "vim exits once told it is done")
      (finally
        (vc/stop! server)
        (.destroyForcibly vim)))))

(deftest ^:integration vim-binds-the-trigger-and-answers-come-back-over-the-channel
  (let [server (vc/start!)
        script (vim-script (str "HiveVesselConnect 127.0.0.1:" (:port server)))
        vim (start-vim! script)
        say {:op :ui/prompt :prompt/id "olympus/say" :prompt/text "Say: "
             :prompt/reply-op {:op :olympus/say :agent-id "ling-1"}
             :prompt/trigger {:panel/id "olympus/flow" :key "s"}}]
    (try
      (vc/await-vim! server 15000)
      (let [target (vc/target server)
            reg (v/standard-registry)
            table (p/ask p/empty-table say)]
        (is (:ok (v/dispatch! reg target [{:op :ui/show-panel :panel/id "olympus/flow"
                                           :doc (d/doc "flow" (d/para "turn 1"))}
                                          say])))
        (testing "entering the panel buffer maps the key to the ask"
          (vc/send-command! server ["ex" "execute 'buffer ' . bufnr('hive://olympus/flow')"] 5000)
          (is (str/includes? (vc/send-command! server ["expr" "maparg('s', 'n')"] 5000) "hive_vessel#ask_serial")))
        (testing "queued answers drain as ops, oldest first; an unknown id is dropped in Vim"
          (vc/send-command! server ["call" "hive_vessel#queue_reply" ["olympus/say" "stop and report"]] 5000)
          (vc/send-command! server ["call" "hive_vessel#queue_reply" ["olympus/say" ""]] 5000)
          (vc/send-command! server ["call" "hive_vessel#queue_reply" ["forged" "x"]] 5000)
          (vc/send-command! server ["call" "hive_vessel#queue_reply" ["olympus/say" "olá"]] 5000)
          (is (= [{:op :olympus/say :agent-id "ling-1" :prompt/id "olympus/say" :prompt/answer "stop and report"}
                  {:op :olympus/say :agent-id "ling-1" :prompt/id "olympus/say" :prompt/answer "olá"}]
                 (:ops (p/take-replies! reg target table))))
          (is (= [] (:ops (p/take-replies! reg target table)))))
        (testing "cancel unmaps the key"
          (is (:ok (v/dispatch! reg target {:op :ui/cancel-prompt :prompt/id "olympus/say"})))
          (is (= "" (wire/read-json (vc/send-command! server ["expr" "maparg('s', 'n')"] 5000)))))
        (is (:ok (v/dispatch! reg target {:op :vim/ex :command "let g:hive_vessel_test_done = 1"}))))
      (is (.waitFor vim 20 TimeUnit/SECONDS) "vim exits once told it is done")
      (finally
        (vc/stop! server)
        (.destroyForcibly vim)))))

(deftest ^:integration vim-discovers-the-wire-and-is-driven-through-the-hub
  (let [dir (str (Files/createTempDirectory "hive-vessel-wire" (make-array java.nio.file.attribute.FileAttribute 0)))
        hello (promise)
        srv (server/start! {:editor "vim" :dir dir
                            :listener (fn [kind _sid msg] (when (= :hello kind) (deliver hello msg)))})
        script (vim-script "HiveVesselConnect"
                           (str "let g:hive_vessel_discovery_dir = " (wire/write-json dir)))
        vim (start-vim! script)]
    (try
      (is (map? (deref hello 15000 nil)) "Vim found the discovery file and said hello")
      (let [h (:hub srv)
            reg (v/standard-registry)
            target (executor/target srv)
            r (v/dispatch! reg target ops)]
        (is (:ok r) (pr-str r))
        (testing "the same session answers HiveOp calls"
          (is (= "vim" (get-in (transport/call! h "editor-status" {}) ["value" "editor"]))))
        (testing "a native reply carries Vim's value through the session's pending table"
          (is (= (expected-lines)
                 (get (hub/native! h ["call" "hive_vessel#panel_lines" ["live"]]) "value"))))
        (testing "HiveOp and natives interleave on one channel"
          (is (= ["live"] (get (hub/native! h ["expr" "keys(get(b:, 'hive_vessel_lines', {})) + ['live']"]) "value")))
          (is (= (count (expected-lines))
                 (get-in (transport/call! h "editor-eval" {"code" "len(hive_vessel#panel_lines('live'))"}) ["value"]))))
        (is (:ok (v/dispatch! reg target {:op :vim/ex :command "let g:hive_vessel_test_done = 1"}))))
      (is (.waitFor vim 20 TimeUnit/SECONDS) "vim exits once told it is done")
      (finally
        (server/stop! srv)
        (.destroyForcibly vim)))))
