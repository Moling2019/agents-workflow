;;; agents-workflow.el --- Orchestrate multiple Claude Code sessions -*- lexical-binding: t; -*-

;; Author: Moling Zhang
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.0") (claude-code "0.4.5") (all-the-icons "5.0.0"))
;; Keywords: tools, ai
;; URL: https://github.com/moling3650/agents-workflow.el

;;; Commentary:
;; An Emacs package for orchestrating multiple Claude Code sessions as a
;; coordinated workflow.  Tracks interactive coding agents alongside
;; autonomous background agents with a unified dashboard, event/trigger
;; system, and Slack monitoring.

;;; Code:
(require 'cl-lib)
(require 'json)
(require 'map)
(require 'all-the-icons)
(require 'claude-dashboard)
(require 'codex-cli)
(require 'opencode-cli)
(require 'omp-cli)

;; Forward declaration; initialized (with a hash-table) near
;; `agents-workflow--start-opencode-interactive'.
(defvar agents-workflow--opencode-fork-pending)
;; Forward declaration; initialized near
;; `agents-workflow--start-omp-interactive'.
(defvar agents-workflow--omp-fork-pending)
;; Dynamic var from the `server' package; the turn-end push receivers read
;; the trailing emacsclient arg from it (same mechanism as claude-code).
(defvar server-eval-args-left)

(defconst agents-workflow--codex-notify-program
  (expand-file-name "bin/agents-workflow-codex-notify"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Notification bridge used by individually configured Codex sessions.")
(require 'databricks-runs nil t)
(require 'jira-board nil t)
(require 'slack-monitor nil t)
(require 'pace-jobs nil t)

;; Forward declarations for claude-code.el
(declare-function claude-code "claude-code")
(declare-function claude-code-new-instance "claude-code")
(declare-function claude-code--find-all-claude-buffers "claude-code")
(declare-function claude-code--find-claude-buffers-for-directory "claude-code")
(declare-function claude-code--buffer-p "claude-code")
(declare-function claude-code--do-send-command "claude-code")
(declare-function claude-code--extract-directory-from-buffer-name "claude-code")
(declare-function claude-code--extract-instance-name-from-buffer-name "claude-code")
(declare-function claude-code--start "claude-code")
(declare-function claude-code--notify "claude-code")
(declare-function claude-code--buffer-name "claude-code")
(declare-function claude-code--term-make "claude-code")
(declare-function claude-code--term-configure "claude-code")
(declare-function claude-code--term-setup-keymap "claude-code")
(declare-function claude-code--term-customize-faces "claude-code")
(declare-function eat-term-set-parameter "eat" (terminal parameter value))
(defvar claude-code-event-hook)
(defvar claude-code-terminal-backend)
(defvar claude-code-program)
(defvar claude-code-program-switches)
(defvar claude-code-process-environment-functions)
(defvar claude-code-start-hook)

;;;; Customization group
(defgroup agents-workflow nil
  "Orchestrate multiple Claude Code sessions."
  :group 'tools
  :prefix "agents-workflow-")

;;;; Core data structures

(cl-defstruct agents-workflow-agent
  "An agent managed by the workflow system.
TYPE is either `interactive' (eat terminal via claude-code.el) or
`autonomous' (background process via claude --print).
BACKEND selects the CLI tool: `claude' (default) or `codex'."
  (name "" :type string)
  (type 'interactive :type symbol)
  (backend 'claude :type symbol)
  (status 'idle :type symbol)
  (directory "" :type string)
  (buffer nil)
  (last-output nil :type (or null string))
  (last-activity nil)
  (on-complete nil :type (or null function))
  (metadata nil :type list)
  ;; Autonomous agent fields (also used by interactive agents)
  (system-prompt nil :type (or null string))
  (system-prompt-file nil :type (or null string))
  (prompt-template nil :type (or null string))
  (interval nil :type (or null number))
  (timeout 120 :type number)
  (queue nil :type list)
  ;; Session persistence
  (session-id nil :type (or null string))
  ;; Git worktree support
  (worktree-path nil :type (or null string))
  ;; Cross-repo support
  (extra-directories nil :type list)
  ;; Internal
  (process nil)
  (timer nil))

(cl-defstruct agents-workflow
  "A workflow orchestrating multiple agents."
  (name "" :type string)
  (directory "" :type string)
  (context-file nil :type (or null string))
  (agents nil :type list)
  (triggers nil :type list)
  (panels nil :type list)
  (state 'stopped :type symbol)
  (paused nil :type boolean))

(defun agents-workflow-agent-all-directories (agent)
  "Return all directories for AGENT: primary + extras."
  (cons (agents-workflow-agent-directory agent)
        (mapcar (lambda (ed) (plist-get ed :directory))
                (agents-workflow-agent-extra-directories agent))))

(defun agents-workflow-agent-extra-dir-count (agent)
  "Return count of extra directories for AGENT."
  (length (agents-workflow-agent-extra-directories agent)))

(defvar agents-workflow--registry (make-hash-table :test 'equal)
  "Hash table of defined workflows, keyed by name.")

(defvar agents-workflow-panel-registry
  '(("databricks" databricks-runs-panel . databricks-runs)
    ("metaflow" metaflow-runs-panel . metaflow-runs)
    ("jira" jira-board-panel . jira-board)
    ("slack" slack-monitor-panel . slack-monitor)
    ("github" github-prs-panel . github-prs)
    ("pace" pace-jobs-panel . pace-jobs))
  "Alist mapping panel name strings to (CONSTRUCTOR . FEATURE).
Each constructor is a zero-arg function returning a panel plist.
FEATURE is the symbol to `require' if the constructor is not yet loaded.")

(defun agents-workflow--panel-names (names)
  "Expand panel NAMES with Metaflow directly below Databricks.
Preserve other panels' order and avoid duplicate Metaflow sections."
  (let (result)
    (dolist (name names)
      (unless (and (equal name "metaflow") (member "databricks" names))
        (cl-pushnew name result :test #'equal))
      (when (equal name "databricks")
        (cl-pushnew "metaflow" result :test #'equal)))
    (nreverse result)))

(defvar agents-workflow--expanded-agents (make-hash-table :test 'equal)
  "Hash table of agent names currently showing expanded directory view.")


;;;; Backend abstraction

(defconst agents-workflow-backend-registry
  '((claude
     :title-idle-pattern "✳"
     :dashboard-types
     ((interactive :icon "computer" :face (:foreground "#89b4fa"))
      (configured  :icon "settings" :face (:foreground "#fab387"))
      (autonomous  :icon "memory"   :face (:foreground "#cba6f7"))))
    (codex
     :title-idle-pattern nil
     :dashboard-types
     ((interactive :icon "code"    :face (:foreground "#10a37f"))
      (configured  :icon "tune"    :face (:foreground "#74aa9c"))
      (autonomous  :icon "android" :face (:foreground "#10a37f"))))
     (opencode
      :title-idle-pattern nil
      :dashboard-types
      ((interactive :icon "developer_board" :face (:foreground "#f2c14e"))
       (configured  :icon "tune"            :face (:foreground "#f2c14e"))
       (autonomous  :icon "toys"            :face (:foreground "#f2c14e"))))
     (omp
      :title-idle-pattern nil
      :dashboard-types
      ((interactive :icon "developer_board" :face (:foreground "#c678dd"))
       (configured  :icon "tune"            :face (:foreground "#c678dd"))
       (autonomous  :icon "toys"            :face (:foreground "#c678dd")))))
  "Backend registry mapping symbols to configuration plists.
Program and switches are managed via defcustoms, not stored here.")

(defun agents-workflow--backend-get (backend key)
  "Get KEY from BACKEND's registry entry."
  (plist-get (alist-get backend agents-workflow-backend-registry) key))

(defun agents-workflow--backend-program (backend)
  "Return the program name for BACKEND."
  (pcase backend
    ('claude claude-code-program)
    ('codex  codex-cli-program)
    ('opencode opencode-cli-program)
    ('omp omp-cli-program)
    (_ (error "Unknown backend: %s" backend))))

(defun agents-workflow--backend-base-switches (backend)
  "Return the base CLI switches for BACKEND."
  (pcase backend
    ('claude claude-code-program-switches)
    ('codex  codex-cli-program-switches)
    ('opencode opencode-cli-program-switches)
    ('omp omp-cli-program-switches)
    (_ nil)))

(defun agents-workflow--backend-type-config (backend type)
  "Return the dashboard config plist for TYPE under BACKEND."
  (let ((types (agents-workflow--backend-get backend :dashboard-types)))
    (alist-get type types)))

(defun agents-workflow--get (name)
  "Get workflow by NAME from registry."
  (gethash name agents-workflow--registry))

(defun agents-workflow--remove (name)
  "Remove workflow NAME from registry."
  (remhash name agents-workflow--registry))

(defun agents-workflow--read-prompt-file (path)
  "Read and return trimmed contents of prompt file at PATH, or nil."
  (when (and path (file-exists-p (expand-file-name path)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name path))
      (string-trim (buffer-string)))))

(defun agents-workflow--resolve-system-prompt (plist)
  "Resolve the system prompt from PLIST.
If `:system-prompt' is set, use it directly.
If `:system-prompt-file' is set, read the file contents.
Returns the prompt string or nil."
  (or (plist-get plist :system-prompt)
      (agents-workflow--read-prompt-file
       (plist-get plist :system-prompt-file))))

(defcustom agents-workflow-elisp-directory
  (expand-file-name "elisp" user-emacs-directory)
  "Directory containing elisp packages.
Used for convention-based system prompt discovery:
when an agent named NAME is started, the file
<elisp-directory>/NAME/system-prompt.md is loaded automatically."
  :type 'directory
  :group 'agents-workflow)

(defun agents-workflow--convention-system-prompt (agent-name)
  "Look up a system prompt by convention for AGENT-NAME.
Checks `agents-workflow-elisp-directory'/AGENT-NAME/system-prompt.md."
  (agents-workflow--read-prompt-file
   (expand-file-name (format "%s/system-prompt.md" agent-name)
                     agents-workflow-elisp-directory)))

(defun agents-workflow--plist-to-agent (plist directory)
  "Create an agent struct from a PLIST spec with DIRECTORY.
If PLIST contains a `:directory' key, use that instead of DIRECTORY."
  (make-agents-workflow-agent
   :name (plist-get plist :name)
   :type (or (plist-get plist :type) 'interactive)
   :backend (or (plist-get plist :backend) 'claude)
   :status 'idle
   :directory (or (plist-get plist :directory) directory)
   :system-prompt (agents-workflow--resolve-system-prompt plist)
   :system-prompt-file (plist-get plist :system-prompt-file)
   :prompt-template (plist-get plist :prompt-template)
   :interval (plist-get plist :interval)
   :timeout (or (plist-get plist :timeout) 120)
   :metadata (plist-get plist :metadata)
   :worktree-path (plist-get plist :worktree-path)
   :extra-directories (plist-get plist :extra-directories)))

(cl-defun agents-workflow-define (name &key directory context-file agents triggers panels)
  "Define a workflow NAME with DIRECTORY, CONTEXT-FILE, AGENTS, TRIGGERS, PANELS.
AGENTS is a list of plists, each describing an agent.
TRIGGERS is a list of trigger plists.
PANELS is a list of panel name strings (e.g. (\"databricks\")) selecting
which optional panels to include in the dashboard.
CONTEXT-FILE, if non-nil, is a path (relative to DIRECTORY or absolute)
to a markdown file whose contents are sent to every agent on startup."
  (let* ((dir (expand-file-name (or directory default-directory)))
         (agent-structs (mapcar (lambda (spec) (agents-workflow--plist-to-agent spec dir))
                                agents))
         (wf (make-agents-workflow
              :name name
              :directory dir
              :context-file context-file
              :agents agent-structs
              :triggers triggers
              :panels panels
              :state 'stopped)))
    (puthash name wf agents-workflow--registry)
    wf))

;;;; Event system

(defun agents-workflow--trigger-matches-p (trigger event)
  "Return non-nil if TRIGGER matches EVENT.
TRIGGER is a plist with :on, optional :from, optional :when,
optional :match (regex against :output), and :do."
  (and (eq (plist-get trigger :on) (plist-get event :event))
       (or (null (plist-get trigger :from))
           (equal (plist-get trigger :from) (plist-get event :agent)))
       (or (null (plist-get trigger :match))
           (let ((output (or (plist-get event :output) "")))
             (string-match-p (plist-get trigger :match) output)))
       (or (null (plist-get trigger :when))
           (funcall (plist-get trigger :when) event))))

(defun agents-workflow--emit (workflow event)
  "Emit EVENT in WORKFLOW, dispatching to matching triggers.
Does nothing if workflow is paused or not running."
  (when (and (eq (agents-workflow-state workflow) 'running)
             (not (agents-workflow-paused workflow)))
    (dolist (trigger (agents-workflow-triggers workflow))
      (when (agents-workflow--trigger-matches-p trigger event)
        (funcall (plist-get trigger :do) workflow event)))))

;;;; Dashboard formatting

(defconst agents-workflow--status-config
  '((running  :icon-fn agents-workflow--spinner-icon :face (:foreground "#a6e3a1"))
    (waiting  :icon "local_cafe"                     :face (:foreground "#f9e2af"))
    (idle     :icon "brightness_3"                   :face (:foreground "#6c7086"))
    (polling  :icon "sync"                           :face (:foreground "#89b4fa"))
    (error    :icon "error_outline"                  :face (:foreground "#f38ba8"))
    (done     :icon "check_circle"                   :face (:foreground "#a6e3a1")))
  "Status display configuration: icon name and face for each status.")

(defconst agents-workflow--type-config
  '((interactive :icon "computer" :face (:foreground "#89b4fa"))
    (configured  :icon "settings" :face (:foreground "#fab387"))
    (autonomous  :icon "memory"   :face (:foreground "#cba6f7")))
  "Agent type display configuration: icon and face.
`configured' is a display-only type for interactive agents that have
a custom system prompt (explicit or convention-based).")

(defconst agents-workflow--state-config
  '((running :label "Running" :face (:foreground "#1e1e2e" :background "#a6e3a1"))
    (stopped :label "Stopped" :face (:foreground "#1e1e2e" :background "#6c7086"))
    (error   :label "Error"   :face (:foreground "#1e1e2e" :background "#f38ba8")))
  "Workflow state badge configuration.")

(defun agents-workflow--spinner-icon ()
  "Return the current spinner frame via claude-dashboard."
  (claude-dashboard-spinner))

(defun agents-workflow--status-label (status)
  "Return a propertized icon for STATUS.
Uses `all-the-icons-material' with :face to preserve the icon font
family while applying the status color."
  (let* ((config (alist-get status agents-workflow--status-config))
         (fg (plist-get (plist-get config :face) :foreground))
         (icon-fn (plist-get config :icon-fn))
         (icon-name (plist-get config :icon)))
    (cond
     (icon-fn (propertize (funcall icon-fn) 'face `(:foreground ,fg)))
     (icon-name (condition-case nil
                    (all-the-icons-material icon-name :face `(:foreground ,fg))
                  (error (propertize "?" 'face `(:foreground ,fg)))))
     (t (propertize "?" 'face `(:foreground ,fg))))))

(defun agents-workflow--effective-type (agent)
  "Return the display type for AGENT.
Interactive agents with a custom system prompt (explicit or
convention-based) display as `configured'."
  (let ((type (agents-workflow-agent-type agent)))
    (if (and (eq type 'interactive)
             (or (agents-workflow-agent-system-prompt agent)
                 (agents-workflow--convention-system-prompt
                  (agents-workflow-agent-name agent))))
        'configured
      type)))

(defun agents-workflow--type-label (type &optional backend)
  "Return a propertized icon for agent TYPE.
When BACKEND is provided, look up from backend registry; otherwise
fall back to the default `agents-workflow--type-config'."
  (let* ((config (if backend
                     (agents-workflow--backend-type-config backend type)
                   (alist-get type agents-workflow--type-config)))
         (fg (plist-get (plist-get config :face) :foreground))
         (icon-name (plist-get config :icon)))
    (condition-case nil
        (all-the-icons-material icon-name :face `(:foreground ,fg))
      (error (propertize "?" 'face `(:foreground ,fg))))))

(defun agents-workflow--agent-name-label (agent)
  "Return a propertized agent name with type-appropriate icon."
  (let* ((type (agents-workflow--effective-type agent))
         (backend (agents-workflow-agent-backend agent))
         (config (or (agents-workflow--backend-type-config backend type)
                     (alist-get type agents-workflow--type-config)))
         (face (plist-get config :face))
         (name (agents-workflow-agent-name agent)))
    (propertize name 'face `(:foreground ,(plist-get face :foreground) :weight bold))))

(defun agents-workflow--state-badge (state)
  "Return a propertized badge string for workflow STATE."
  (let* ((config (alist-get state agents-workflow--state-config))
         (label (or (plist-get config :label) (symbol-name state)))
         (face (plist-get config :face)))
    (propertize (format " %s " label) 'face face)))


(defun agents-workflow--format-last-activity (timestamp)
  "Format TIMESTAMP as a relative time string."
  (if (null timestamp)
      (propertize "—" 'face '(:foreground "#585b70"))
    (let* ((delta (- (float-time) timestamp))
           (text (cond
                  ((< delta 60) (format "%ds ago" (truncate delta)))
                  ((< delta 3600) (format "%dm ago" (truncate (/ delta 60))))
                  ((< delta 86400) (format "%dh ago" (truncate (/ delta 3600))))
                  (t (format "%dd ago" (truncate (/ delta 86400)))))))
      (propertize text 'face '(:foreground "#a6adc8")))))

(defun agents-workflow--chrome-line-p (line)
  "Return non-nil if LINE is Claude Code UI chrome, not agent prose."
  (let ((trimmed (string-trim line)))
    (or (string-empty-p trimmed)
        ;; Separator lines (all dashes/box-drawing, possibly with agent name)
        (string-match-p "\\`[─│┌┐└┘├┤┬┴┼╭╮╰╯━┃═║ a-zA-Z0-9_-]*\\'"
                        trimmed)
        ;; But only if it's mostly box-drawing (>50% non-alnum)
        (and (string-match-p "[─━═]" trimmed)
             (> (length (replace-regexp-in-string "[[:alnum:]_ -]" "" trimmed))
                (/ (length trimmed) 2)))
        ;; Status bar
        (string-match-p "⏵" trimmed)
        ;; Tool calls and results
        (string-match-p "\\`⏺" trimmed)
        (string-match-p "\\`⎿" trimmed)
        ;; User prompt
        (string-match-p "\\`❯" trimmed)
        ;; Thinking / completion / status markers
        (string-match-p "\\`[✶✻✢✽·]" trimmed)
        ;; Action menus
        (string-match-p "\\`→ \\[" trimmed)
        ;; Spinner-only lines
        (string-match-p "\\`[⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏⠂⠐✳● ]*\\'" trimmed)
        ;; Error noise from terminal
        (string-match-p "\\`\\*ERROR\\*" trimmed)
        ;; Buddy companion pet lines (raw &_ or cleaned (✦>) pattern)
        (string-match-p "&_" trimmed)
        (string-match-p "(✦>)" trimmed)
        (string-match-p "Brinecaw" trimmed)
        ;; No alphanumeric content at all
        (not (string-match-p "[[:alnum:]]" trimmed)))))

(defun agents-workflow--last-meaningful-line (text)
  "Extract the first line of the last prose block from TEXT.
Strips terminal escapes, then finds the last contiguous block of
non-chrome lines and returns its first line.  This gives the opening
sentence of the agent's last response rather than a trailing fragment."
  (when (and text (not (string-empty-p text)))
    (let* (;; Strip OSC sequences: ESC ] ... BEL/ST
           (clean (replace-regexp-in-string "\033\\][^\007\033]*[\007\033\\\\]?" "" text))
           ;; Strip CSI sequences: ESC [ ... letter
           (clean (replace-regexp-in-string "\033\\[[0-9;]*[a-zA-Z]" "" clean))
           ;; Strip remaining control chars except newline
           (clean (replace-regexp-in-string "[[:cntrl:]&&[^\n]]" "" clean))
           (lines (split-string clean "\n"))
           ;; Find the last contiguous block of prose lines
           (block-start nil)
           (block-end nil)
           (in-prose nil)
           (i (1- (length lines))))
      ;; Scan backwards: find end of last prose block, then its start
      (while (>= i 0)
        (let ((chrome (agents-workflow--chrome-line-p (nth i lines))))
          (cond
           ;; Haven't found prose yet — skip chrome
           ((and (not block-end) chrome)
            nil)
           ;; Found first prose line (from bottom)
           ((and (not block-end) (not chrome))
            (setq block-end i
                  in-prose t))
           ;; In prose block, still prose — extend start
           ((and in-prose (not chrome))
            nil)
           ;; In prose block, hit chrome — block starts at next line
           ((and in-prose chrome)
            (setq block-start (1+ i)
                  in-prose nil))))
        (cl-decf i))
      ;; If we never hit chrome before reaching top, block starts at 0
      (when (and block-end (not block-start))
        (setq block-start (if in-prose 0 block-end)))
      (when block-start
        (string-trim (nth block-start lines))))))

(defun agents-workflow--last-output-column-offset ()
  "Compute the character offset where the Last Output column starts.
Sums widths and padding of all preceding columns."
  (let ((offset 2)  ;; leading indent
        (columns [("Agent" 16 t) ("T" 3 t) ("S" 3 nil) ("Dir" 18 nil) ("Activity" 10 nil)])
        (padding 2))
    (cl-loop for col across columns
             do (setq offset (+ offset (cadr col) padding)))
    offset))

(defun agents-workflow--format-output (text _max-width)
  "Extract the last meaningful line from TEXT.
Returns a propertized string with subdued face and wrap-prefix
so wrapped lines align with the Last Output column."
  (let* ((line (agents-workflow--last-meaningful-line text))
         (out (if (or (null line) (string-empty-p line))
                  "—"
                line))
         (prefix (make-string (agents-workflow--last-output-column-offset) ?\s)))
    (propertize out
                'face '(:foreground "#9399b2")
                'wrap-prefix prefix)))

;;;; Dashboard entries and header

(defun agents-workflow--dir-label (agent)
  "Return a propertized directory label for AGENT.
If AGENT has a worktree-path, show the worktree name with a branch icon
colored cyan.  Otherwise show the basename of the agent's directory in gray.
Appends (+N) badge when extra-directories is non-empty."
  (let* ((wt (agents-workflow-agent-worktree-path agent))
         (base (if wt
                   (let ((name (file-name-nondirectory (directory-file-name wt)))
                         (icon (condition-case nil (all-the-icons-octicon "git-branch") (error ""))))
                     (propertize (format "%s %s" icon name) 'face '(:foreground "#89dceb")))
                 (propertize (file-name-nondirectory
                              (directory-file-name (agents-workflow-agent-directory agent)))
                             'face '(:foreground "#6c7086"))))
         (n (agents-workflow-agent-extra-dir-count agent)))
    (if (> n 0)
        (concat base (propertize (format " (+%d)" n) 'face '(:foreground "#6c7086")))
      base)))

(defun agents-workflow--extra-dir-labels (agent)
  "Return list of propertized labels for AGENT's extra directories.
Each label is prefixed with a tree character."
  (let* ((extras (agents-workflow-agent-extra-directories agent))
         (len (length extras))
         (labels nil))
    (dotimes (i len)
      (let* ((ed (nth i extras))
             (dir (plist-get ed :directory))
             (wt (plist-get ed :worktree-path))
             (is-last (= i (1- len)))
             (prefix (propertize (if is-last "└ " "├ ") 'face '(:foreground "#45475a")))
             (name (if wt
                       (let ((icon (condition-case nil (all-the-icons-octicon "git-branch") (error ""))))
                         (propertize (format "%s %s" icon (file-name-nondirectory (directory-file-name wt)))
                                     'face '(:foreground "#89dceb")))
                     (propertize (file-name-nondirectory (directory-file-name dir))
                                 'face '(:foreground "#6c7086")))))
        (push (concat prefix name) labels)))
    (nreverse labels)))

(defun agents-workflow--agent-personal-p (agent)
  "Non-nil if AGENT belongs in the dashboard's Personal section.
True when its metadata marks a personal account: an explicit `:section'
of personal, or a `:config-home' (it runs under a non-default account
home such as ~/.claude-personal).  Everything else is Work."
  (let ((md (agents-workflow-agent-metadata agent)))
    (or (eq (plist-get md :section) 'personal)
        (equal (plist-get md :section) "personal")
        (and (plist-get md :config-home) t))))

(defvar-local agents-workflow--codex-reply-cache nil
  "Cached (SESSION-ID . LAST-OUTPUT) for this Codex terminal.
Keep completion text across workflow reloads, including a cached nil when
the session has no completed reply yet.")

(defun agents-workflow--sync-codex-display (agent buffer)
  "Reconcile AGENT's display fields with its live Codex BUFFER.
This repairs restored workflow records even if no status transition fires.
Backfill missing output once per session, without emitting workflow events
from dashboard rendering."
  (with-current-buffer buffer
    (let ((status (cond
                   ((codex-cli--working-p) 'running)
                   ((eq codex-cli--status 'working) 'running)
                   ((eq codex-cli--status 'idle) 'waiting))))
      (when (and status (not (eq status (agents-workflow-agent-status agent))))
        (setf (agents-workflow-agent-status agent) status
              (agents-workflow-agent-last-activity agent) (float-time))))
    (when-let ((sid (agents-workflow-agent-session-id agent)))
      (when (and agents-workflow--codex-reply-cache
                 (not (equal (car agents-workflow--codex-reply-cache) sid)))
        (setq agents-workflow--codex-reply-cache nil)
        (setf (agents-workflow-agent-last-output agent) nil))
      (unless (agents-workflow-agent-last-output agent)
        (unless (equal (car agents-workflow--codex-reply-cache) sid)
          (setq agents-workflow--codex-reply-cache
                (cons sid
                      (agents-workflow--last-sentence
                       (agents-workflow--codex-last-assistant-message
                        (agents-workflow-agent-directory agent) sid
                        (plist-get (agents-workflow-agent-metadata agent)
                                   :config-home))))))
        (setf (agents-workflow-agent-last-output agent)
              (cdr agents-workflow--codex-reply-cache))))))

(defun agents-workflow--dashboard-entries (workflow &optional filter)
  "Generate dashboard entries from WORKFLOW agents.
Returns a list of (ID [col-values ...]) for the agents panel :entries function.
For agents with a live buffer, extracts fresh output on each refresh
cycle rather than relying solely on the title-watcher event.
When an agent is expanded, extra directory sub-rows are appended.
When FILTER is non-nil, only agents satisfying it are included."
  (mapcan
   (lambda (agent)
     ;; Try to reconnect stale/nil buffer references on each refresh
     (let ((buf (or (agents-workflow--ensure-agent-buffer agent)
                    (agents-workflow-agent-buffer agent))))
       (when (and (buffer-live-p buf)
                  (eq (agents-workflow-agent-backend agent) 'codex))
         (agents-workflow--sync-codex-display agent buf))
       ;; Detect dead buffers and mark agent idle
       (when (and (not (and buf (buffer-live-p buf)))
                  (eq (agents-workflow-agent-type agent) 'interactive)
                  buf
                  (not (eq (agents-workflow-agent-status agent) 'idle)))
         (setf (agents-workflow-agent-status agent) 'idle)
         (setf (agents-workflow-agent-buffer agent) nil)))
     (let ((main-row
            (list (agents-workflow-agent-name agent)
                  (vector
                   (agents-workflow--agent-name-label agent)
                   (agents-workflow--type-label (agents-workflow--effective-type agent)
                                               (agents-workflow-agent-backend agent))
                   (agents-workflow--status-label (agents-workflow-agent-status agent))
                   (agents-workflow--dir-label agent)
                   (agents-workflow--format-last-activity
                    (agents-workflow-agent-last-activity agent))
                   (agents-workflow--format-output
                    (agents-workflow-agent-last-output agent)
                    0)))))
       (if (and (gethash (agents-workflow-agent-name agent)
                         agents-workflow--expanded-agents)
                (> (agents-workflow-agent-extra-dir-count agent) 0))
           ;; Expanded: main row + sub-rows
           (let ((sub-rows
                  (let ((idx 0))
                    (mapcar (lambda (label)
                              (prog1
                                  (list (format "%s::extra-%d"
                                               (agents-workflow-agent-name agent) idx)
                                        (vector "" "" "" label "" ""))
                                (cl-incf idx)))
                            (agents-workflow--extra-dir-labels agent)))))
             (cons main-row sub-rows))
         ;; Collapsed: just main row
         (list main-row))))
   (if filter
       (cl-remove-if-not filter (agents-workflow-agents workflow))
     (agents-workflow-agents workflow))))

;;;; Dashboard panel (for claude-dashboard.el compositor)

(defun agents-workflow--panel-toggle-expand (_wf-name row-id)
  "Toggle expanded directory view for agent ROW-ID."
  ;; Strip ::extra-N suffix if on a sub-row
  (let ((agent-name (if (string-match "\\(.+\\)::extra-" row-id)
                        (match-string 1 row-id)
                      row-id)))
    (if (gethash agent-name agents-workflow--expanded-agents)
        (remhash agent-name agents-workflow--expanded-agents)
      (puthash agent-name t agents-workflow--expanded-agents))
    (claude-dashboard-refresh-all)))

(defun agents-workflow-agents-panel (workflow &optional section)
  "Return a dashboard panel plist for WORKFLOW's agents.
For use with `claude-dashboard-create'.
SECTION nil shows all agents in one \"Agents\" panel; `work' or `personal'
restricts to that group and titles the panel accordingly, so the dashboard
can render Work and Personal as two separate sections."
  (let* ((wf-name (agents-workflow-name workflow))
         (filter (pcase section
                   ('personal #'agents-workflow--agent-personal-p)
                   ('work (lambda (a) (not (agents-workflow--agent-personal-p a))))
                   (_ nil)))
         (name (pcase section
                 ('personal "agents-personal") ('work "agents-work") (_ "agents")))
         (title (pcase section
                  ('personal "Personal") ('work "Work") (_ "Agents"))))
    (list
     :name name
     :title title
     :columns [("Agent" 16 t) ("T" 3 t) ("S" 3 nil)
               ("Dir" 18 nil) ("Activity" 10 nil) ("Last Output" 0 nil)]
     :entries (lambda ()
                (when-let ((wf (agents-workflow--get wf-name)))
                  (mapcar (lambda (e) (cons (car e) (cadr e)))
                          (agents-workflow--dashboard-entries wf filter))))
     :actions `(("RET" . ,(lambda (_panel row-id)
                            (agents-workflow--panel-visit-agent wf-name row-id)))
                ("s" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-send-command wf-name row-id)))
                ("l" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-link-agent wf-name row-id)))
                ("a" . ,(lambda (_panel _row-id)
                          (agents-workflow--panel-add-agent wf-name)))
                ("R" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-rename-agent wf-name row-id)))
                ("d" . ,(lambda (_panel row-id)
                          (if (string-match "\\(.+\\)::extra-\\([0-9]+\\)" row-id)
                              (agents-workflow--panel-remove-extra-dir
                               wf-name (match-string 1 row-id)
                               (string-to-number (match-string 2 row-id)))
                            (agents-workflow--panel-delete-agent wf-name row-id))))
                ("i" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-insert-directory wf-name row-id)))
                ("C-o" . ,(lambda (_panel row-id)
                            (agents-workflow--panel-toggle-expand wf-name row-id)))
                ("C-k C-k" . ,(lambda (_panel row-id)
                                (agents-workflow--panel-kill-agent wf-name row-id)))
                ("c" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-fork-agent wf-name row-id))))
     :interval 3
     :context wf-name)))

(defcustom agents-workflow-side-panel-width 40
  "Column width for the always-visible side dashboard."
  :type 'integer
  :group 'agents-workflow)

(defvar agents-workflow--side-buffer-name "*claude-dashboard:side*"
  "Single buffer name reused by the side dashboard.")

(defvar agents-workflow--side-current-wf nil
  "Workflow name currently displayed in the side dashboard.")

(defun agents-workflow-agents-panel-compact (workflow &optional section)
  "Slim agents panel for use in a narrow side window.
Drops Type / Dir / Activity columns; keeps Name + Status + Last Output.
SECTION nil shows all agents; `work'/`personal' restrict and retitle, so the
side panel can render Work and Personal as two sections like the main
dashboard."
  (let* ((wf-name (agents-workflow-name workflow))
         (filter (pcase section
                   ('personal #'agents-workflow--agent-personal-p)
                   ('work (lambda (a) (not (agents-workflow--agent-personal-p a))))
                   (_ nil)))
         (name (pcase section
                 ('personal "agents-personal") ('work "agents-work") (_ "agents")))
         (title (pcase section
                  ('personal "Personal") ('work "Work") (_ "Agents"))))
    (list
     :name name
     :title title
     :columns [("Agent" 14 t) ("S" 3 nil) ("Last Output" 0 nil)]
     :entries (lambda ()
                (when-let ((wf (agents-workflow--get wf-name)))
                  ;; --dashboard-entries returns (id [Agent T S Dir Activity LastOutput])
                  ;; Pull just (id [Agent S LastOutput]) for the compact view.
                  (mapcar (lambda (e)
                            (let* ((id (car e))
                                   (full (cadr e)))
                              (cons id (vector (aref full 0)
                                               (aref full 2)
                                               (aref full 5)))))
                          (agents-workflow--dashboard-entries wf filter))))
     ;; Full action set (mirrors `agents-workflow-agents-panel') so every
     ;; shortcut works from the side panel, and the compact mode-line lists
     ;; them all.
     :actions `(("RET" . ,(lambda (_panel row-id)
                            (agents-workflow--panel-visit-agent wf-name row-id)))
                ("s" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-send-command wf-name row-id)))
                ("l" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-link-agent wf-name row-id)))
                ("a" . ,(lambda (_panel _row-id)
                          (agents-workflow--panel-add-agent wf-name)))
                ("R" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-rename-agent wf-name row-id)))
                ("d" . ,(lambda (_panel row-id)
                          (if (string-match "\\(.+\\)::extra-\\([0-9]+\\)" row-id)
                              (agents-workflow--panel-remove-extra-dir
                               wf-name (match-string 1 row-id)
                               (string-to-number (match-string 2 row-id)))
                            (agents-workflow--panel-delete-agent wf-name row-id))))
                ("i" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-insert-directory wf-name row-id)))
                ("C-o" . ,(lambda (_panel row-id)
                            (agents-workflow--panel-toggle-expand wf-name row-id)))
                ("C-k C-k" . ,(lambda (_panel row-id)
                                (agents-workflow--panel-kill-agent wf-name row-id)))
                ("c" . ,(lambda (_panel row-id)
                          (agents-workflow--panel-fork-agent wf-name row-id))))
     :interval 3
     :context wf-name)))

(defun agents-workflow--side-display-buffer (buf)
  "Display BUF in a sticky left side window of `agents-workflow-side-panel-width'."
  (display-buffer
   buf
   `((display-buffer-in-side-window)
     (side . left)
     (slot . 0)
     (window-width . ,agents-workflow-side-panel-width)
     (window-parameters
      ;; Stick around through C-x 1 and don't get cycled into by C-x o.
      (no-delete-other-windows . t)
      (no-other-window . t)))))

(defun agents-workflow-side-dashboard (&optional workflow-name)
  "Open the always-visible compact side dashboard for WORKFLOW-NAME.
If WORKFLOW-NAME is nil, uses the workflow of the currently focused
`*claude-dashboard:<name>*' buffer (if any), or the workflow of an agent
buffer at point, or prompts.  The side panel auto-updates whenever you
open a different workflow's main dashboard."
  (interactive)
  (let* ((name (or workflow-name
                   agents-workflow--side-current-wf
                   ;; Try to infer from current buffer name.
                   (and (string-match "^\\*claude-dashboard:\\([^:]+\\)\\*"
                                      (buffer-name))
                        (match-string 1 (buffer-name)))
                   (and (hash-table-keys agents-workflow--registry)
                        (completing-read "Side dashboard for workflow: "
                                         (hash-table-keys agents-workflow--registry)
                                         nil t))))
         (wf (and name (agents-workflow--get name))))
    (unless wf (user-error "No workflow named %s" (or name "<nil>")))
    (setq agents-workflow--side-current-wf name)
    ;; Create/refresh a single shared side buffer (not <wf>-specific so the
    ;; layout doesn't churn when switching workflows).
    (let* ((has-personal (cl-some #'agents-workflow--agent-personal-p
                                  (agents-workflow-agents wf)))
           (panels (if has-personal
                       (list (agents-workflow-agents-panel-compact wf 'work)
                             (agents-workflow-agents-panel-compact wf 'personal))
                     (list (agents-workflow-agents-panel-compact wf)))))
      ;; Mirror the main dashboard's optional-panel list.  Same auto-require
      ;; + registry-lookup pattern as `agents-workflow-dashboard'.
      (dolist (panel-name (agents-workflow--panel-names (agents-workflow-panels wf)))
        (when-let ((entry (alist-get panel-name agents-workflow-panel-registry
                                     nil nil #'equal)))
          (let ((constructor (car entry))
                (feature (cdr entry)))
            (unless (fboundp constructor)
              (require feature nil t))
            (when (fboundp constructor)
              (setq panels (append panels (list (funcall constructor))))))))
      (let ((buf (claude-dashboard-create
                  :name "side"
                  :header (lambda ()
                            (let ((wf-now (agents-workflow--get
                                           agents-workflow--side-current-wf)))
                              (when wf-now
                                (format " %s"
                                        (agents-workflow-name wf-now)))))
                  :panels panels)))
        (with-current-buffer buf
          ;; Narrow window: render the key hints compactly so all of the
          ;; agents panel's shortcuts fit on one mode-line.
          (setq-local claude-dashboard--compact-mode-line t)
          ;; The side window isn't the selected window, so its buffer-local
          ;; `post-command-hook' never fires to build the mode-line.  Seed it
          ;; now from the primary (agents) panel; focusing the window and
          ;; moving over rows refreshes it per-panel from there.
          (setq mode-line-format
                (claude-dashboard--build-mode-line-for-panel (car panels))))
        (agents-workflow--side-display-buffer buf)
        buf))))

(defun agents-workflow-side-focus ()
  "Move point into the side dashboard window.
Opens the side dashboard first if it isn\\='t already showing.
Bypasses the `no-other-window' parameter, which is what makes
`C-x o' skip the side panel.  Suggested binding: bind
`agents-workflow-side-focus' to a global key such as C-c W."
  (interactive)
  (let ((buf (or (get-buffer agents-workflow--side-buffer-name)
                 (agents-workflow-side-dashboard))))
    (let ((win (get-buffer-window buf)))
      (unless win
        ;; Side panel buffer exists but isn't displayed — re-display it.
        (agents-workflow--side-display-buffer buf)
        (setq win (get-buffer-window buf)))
      (when win
        (select-window win)))))

(defun agents-workflow--side-follow-current ()
  "If the side dashboard is open, repoint it at the workflow whose
main dashboard is currently selected.  Wired into `agents-workflow-dashboard'
via after-advice so the side panel follows your focus."
  (when (and (get-buffer agents-workflow--side-buffer-name)
             (string-match "^\\*claude-dashboard:\\([^:*]+\\)\\*"
                           (buffer-name)))
    (let ((wf-name (match-string 1 (buffer-name))))
      (unless (equal wf-name "side")
        (when (and wf-name
                   (not (equal wf-name agents-workflow--side-current-wf)))
          (agents-workflow-side-dashboard wf-name))))))

(advice-add 'agents-workflow-dashboard :after
            (lambda (&rest _)
              (agents-workflow--side-follow-current)))

(defun agents-workflow--panel-find-agent (wf-name row-id)
  "Find agent with name ROW-ID in workflow WF-NAME."
  (when-let ((wf (agents-workflow--get wf-name)))
    (agents-workflow--find-agent-by-name wf row-id)))

;;;; Backend-generic send helper

(defun agents-workflow--send-to-interactive (agent buffer cmd)
  "Send CMD to interactive AGENT via BUFFER, dispatching by backend."
  (pcase (agents-workflow-agent-backend agent)
    ('claude
     (with-current-buffer buffer
       (claude-code--do-send-command cmd)))
    ('codex
     (codex-cli--send-command cmd buffer))
    ('opencode
     (opencode-cli--send-command cmd buffer))
    ('omp
     (omp-cli--send-command cmd buffer))
    (_ (error "Unknown backend: %s" (agents-workflow-agent-backend agent)))))

(defun agents-workflow--ensure-agent-buffer (agent)
  "Return AGENT's live buffer, reconnecting if necessary.
If the agent's buffer field is nil or the buffer is dead, search for
a matching buffer by instance name, dispatching by backend.  First
tries the agent's directory, then falls back to all buffers.  Returns
the live buffer or nil."
  (let ((buf (agents-workflow-agent-buffer agent)))
    (if (and buf (buffer-live-p buf))
        buf
      ;; Try to reconnect — first by directory, then globally
      (let* ((dir (agents-workflow-agent-directory agent))
             (name (agents-workflow-agent-name agent))
             (backend (agents-workflow-agent-backend agent))
             (candidates
              (pcase backend
                ('codex
                 (when (fboundp 'codex-cli--find-buffers-for-directory)
                   (or (codex-cli--find-buffers-for-directory dir)
                       (codex-cli--find-buffers))))
                ('opencode
                 (when (fboundp 'opencode-cli--find-buffers-for-directory)
                   (or (opencode-cli--find-buffers-for-directory dir)
                       (opencode-cli--find-buffers))))
                ('omp
                 (when (fboundp 'omp-cli--find-buffers-for-directory)
                   (or (omp-cli--find-buffers-for-directory dir)
                       (omp-cli--find-buffers))))
                (_ ; claude (default)
                 (when (fboundp 'claude-code--find-claude-buffers-for-directory)
                   (or (claude-code--find-claude-buffers-for-directory dir)
                       (claude-code--find-all-claude-buffers))))))
             (extract-fn
              (pcase backend
                ('codex #'codex-cli--extract-instance-name)
                ('opencode #'opencode-cli--extract-instance-name)
                ('omp #'omp-cli--extract-instance-name)
                (_ #'claude-code--extract-instance-name-from-buffer-name)))
             (matching (cl-find-if
                        (lambda (b)
                          (equal (funcall extract-fn (buffer-name b))
                                 name))
                        candidates)))
        (when (and matching (buffer-live-p matching))
          (setf (agents-workflow-agent-buffer agent) matching)
          ;; Re-install title watcher so the closure captures this
          ;; agent object (not a stale one from a previous session)
          (agents-workflow--install-title-watcher agent)
          matching)))))

(defun agents-workflow--visit-agent-display-action ()
  "Return the `display-buffer' action used by `--panel-visit-agent'.
Stickiness is conditional: if the side dashboard is open, the main
dashboard's window can be displaced by the agent buffer (the side panel
still keeps agents in view).  If the side dashboard is not open, the
main dashboard's window is preserved and the agent opens elsewhere."
  (let ((side-open (and (get-buffer agents-workflow--side-buffer-name)
                        (get-buffer-window
                         agents-workflow--side-buffer-name))))
    `((display-buffer-reuse-window
       display-buffer-use-some-window)
      (inhibit-same-window . ,(not side-open)))))

(defun agents-workflow--panel-visit-agent (wf-name row-id)
  "Visit agent ROW-ID from workflow WF-NAME.
Stickiness of the dashboard window depends on whether the side
dashboard is open — see `agents-workflow--visit-agent-display-action'.
If the agent's buffer field is nil or stale, try to reconnect.
If no buffer exists at all, offer to relaunch the agent."
  (if-let ((agent (agents-workflow--panel-find-agent wf-name row-id)))
      (if-let ((buf (agents-workflow--ensure-agent-buffer agent)))
          (pop-to-buffer buf (agents-workflow--visit-agent-display-action))
        ;; No buffer — relaunch the agent
        (when (y-or-n-p (format "Agent %s has no buffer. Relaunch? " row-id))
          (let ((wf (agents-workflow--get wf-name)))
            (agents-workflow--start-agent agent wf)
            (run-at-time 1 nil
                         (lambda ()
                           (when-let ((buf (agents-workflow--ensure-agent-buffer agent)))
                             (pop-to-buffer buf
                                            (agents-workflow--visit-agent-display-action))))))))
    (message "Agent %s not found" row-id)))

(defun agents-workflow--panel-send-command (wf-name row-id)
  "Send a command to agent ROW-ID from workflow WF-NAME."
  (if-let ((agent (agents-workflow--panel-find-agent wf-name row-id)))
      (let ((cmd (read-string (format "Send to %s: " row-id))))
        (pcase (agents-workflow-agent-type agent)
          ('interactive
           (if-let ((buf (agents-workflow--ensure-agent-buffer agent)))
               (agents-workflow--send-to-interactive agent buf cmd)
             (message "Agent %s has no buffer" row-id)))
          ('autonomous
           (agents-workflow--enqueue-autonomous agent cmd))))
    (message "Agent %s not found" row-id)))

(defun agents-workflow--panel-link-agent (wf-name row-id)
  "Link an existing Claude session to agent ROW-ID in workflow WF-NAME."
  (if-let ((agent (agents-workflow--panel-find-agent wf-name row-id)))
      (if (eq (agents-workflow-agent-type agent) 'interactive)
          (let* ((all-bufs (pcase (agents-workflow-agent-backend agent)
                              ('codex (when (fboundp 'codex-cli--find-buffers)
                                        (codex-cli--find-buffers)))
                              ('opencode (when (fboundp 'opencode-cli--find-buffers)
                                           (opencode-cli--find-buffers)))
                              ('omp (when (fboundp 'omp-cli--find-buffers)
                                      (omp-cli--find-buffers)))
                              (_ (when (fboundp 'claude-code--find-all-claude-buffers)
                                   (claude-code--find-all-claude-buffers)))))
                 (buf-names (mapcar #'buffer-name all-bufs)))
            (if buf-names
                (let* ((chosen (completing-read
                                (format "Link %s to session: " row-id)
                                buf-names nil t))
                       (buf (get-buffer chosen))
                       (session-name (agents-workflow--extract-session-name buf)))
                  (setf (agents-workflow-agent-buffer agent) buf)
                  (when-let ((sid (agents-workflow--extract-session-id-from-process buf)))
                    (setf (agents-workflow-agent-session-id agent) sid))
                  (when-let ((session-dir (claude-code--extract-directory-from-buffer-name
                                           (buffer-name buf))))
                    (setf (agents-workflow-agent-directory agent)
                          (file-truename session-dir)))
                  (setf (agents-workflow-agent-status agent) 'waiting)
                  (setf (agents-workflow-agent-last-activity agent) (float-time))
                  (agents-workflow--install-title-watcher agent)
                  (when (and session-name
                             (not (equal session-name (agents-workflow-agent-name agent))))
                    (when (y-or-n-p (format "Rename agent to \"%s\"? " session-name))
                      (let ((old-name (agents-workflow-agent-name agent)))
                        (when-let ((wf (agents-workflow--get wf-name)))
                          (dolist (trigger (agents-workflow-triggers wf))
                            (when (equal (plist-get trigger :from) old-name)
                              (plist-put trigger :from session-name))))
                        (setf (agents-workflow-agent-name agent) session-name))))
                  (when-let ((wf (agents-workflow--get wf-name)))
                    (when (agents-workflow--resolve-context-file wf)
                      (when (y-or-n-p "Send workflow context file to this agent? ")
                        (agents-workflow--send-context-to-agent agent wf))))
                  (claude-dashboard-refresh-all)
                  (message "Linked %s to %s" (agents-workflow-agent-name agent) chosen))
              (message "No Claude Code sessions running")))
        (message "Agent %s is autonomous, cannot link" row-id))
    (message "Agent %s not found" row-id)))

(defun agents-workflow--list-worktrees (directory)
  "List git worktrees under DIRECTORY.
Returns an alist of (NAME . PATH) parsed from `git worktree list'."
  (let* ((default-directory directory)
         (output (string-trim
                  (shell-command-to-string "git worktree list --porcelain 2>/dev/null")))
         (worktrees nil))
    (when (not (string-empty-p output))
      (let ((blocks (split-string output "\n\n" t)))
        (dolist (block blocks)
          (let ((path nil) (branch nil))
            (dolist (line (split-string block "\n" t))
              (cond
               ((string-prefix-p "worktree " line)
                (setq path (substring line 9)))
               ((string-prefix-p "branch " line)
                (setq branch (file-name-nondirectory (substring line 7))))))
            (when (and path branch)
              (push (cons branch path) worktrees))))))
    (nreverse worktrees)))

(defun agents-workflow--ensure-worktrees-ignored (directory)
  "Ensure .worktrees is listed in DIRECTORY's .gitignore."
  (let ((gitignore (expand-file-name ".gitignore" directory)))
    (if (file-exists-p gitignore)
        (let ((content (with-temp-buffer
                         (insert-file-contents gitignore)
                         (buffer-string))))
          (unless (string-match-p "^.worktrees$" content)
            (with-temp-file gitignore
              (insert content)
              (unless (string-suffix-p "\n" content)
                (insert "\n"))
              (insert ".worktrees\n"))))
      (with-temp-file gitignore
        (insert ".worktrees\n")))))

(defun agents-workflow--list-branches (directory)
  "List local and remote branch names in DIRECTORY's git repo.
Returns a list of branch name strings (without remotes/origin/ prefix)."
  (let* ((default-directory directory)
         (output (string-trim
                  (shell-command-to-string
                   "git branch -a --format='%(refname:short)' 2>/dev/null")))
         (branches nil))
    (dolist (line (split-string output "\n" t))
      (let ((name (if (string-prefix-p "origin/" line)
                      (substring line 7)
                    line)))
        (unless (or (string-prefix-p "HEAD" name)
                    (member name branches))
          (push name branches))))
    (nreverse branches)))

(defun agents-workflow--create-worktree (directory branch-name &optional new-branch)
  "Create a git worktree at DIRECTORY/.worktrees/BRANCH-NAME.
When NEW-BRANCH is non-nil, create a new branch with `-b'.
Otherwise check out the existing BRANCH-NAME.
Ensures .worktrees is gitignored.  Returns the worktree path."
  (let* ((wt-dir (expand-file-name ".worktrees" directory))
         (wt-path (expand-file-name branch-name wt-dir))
         (default-directory directory))
    (unless (file-directory-p wt-dir)
      (make-directory wt-dir t))
    (agents-workflow--ensure-worktrees-ignored directory)
    (let* ((cmd (if new-branch
                    (format "git worktree add %s -b %s 2>&1"
                            (shell-quote-argument wt-path)
                            (shell-quote-argument branch-name))
                  (format "git worktree add %s %s 2>&1"
                          (shell-quote-argument wt-path)
                          (shell-quote-argument branch-name))))
           (result (shell-command-to-string cmd)))
      (if (file-directory-p wt-path)
          (progn
            (message "Created worktree: %s" result)
            wt-path)
        (user-error "Failed to create worktree: %s" result)))))

(defun agents-workflow--prompt-worktree (base-dir agent-name)
  "Prompt user to select a worktree or branch in BASE-DIR.
AGENT-NAME is used as the default for new branch names.
Returns (DIR . WORKTREE-PATH) where WORKTREE-PATH is nil if
the user chose to use the base directory directly."
  (let* ((existing (agents-workflow--list-worktrees base-dir))
         (choices (append (mapcar (lambda (wt) (format "%s (%s)" (car wt) (cdr wt)))
                                  existing)
                          '("Existing branch" "New branch" "Use base directory")))
         (choice (completing-read "Worktree: " choices nil t)))
    (cond
     ((equal choice "New branch")
      (let* ((branch (read-string "New branch name: " agent-name))
             (path (agents-workflow--create-worktree base-dir branch t)))
        (cons path path)))
     ((equal choice "Existing branch")
      (let* ((branches (agents-workflow--list-branches base-dir))
             (branch (completing-read "Branch: " branches nil t))
             (path (agents-workflow--create-worktree base-dir branch)))
        (cons path path)))
     ((equal choice "Use base directory")
      (cons base-dir nil))
     (t
      ;; Selected an existing worktree
      (let ((selected (nth (cl-position choice choices :test #'equal) existing)))
        (cons (cdr selected) (cdr selected)))))))

(defun agents-workflow--panel-add-agent (wf-name)
  "Add a new interactive agent to workflow WF-NAME."
  (when-let ((wf (agents-workflow--get wf-name)))
    (let ((name (read-string "Agent name: ")))
      (when (string-empty-p name)
        (user-error "Agent name cannot be empty"))
      (when (agents-workflow--find-agent-by-name wf name)
        (user-error "Agent %s already exists" name))
      (let* ((backend-str (completing-read "Backend: " '("claude" "codex" "opencode" "omp") nil t nil nil "claude"))
             (backend (intern backend-str))
             (account (completing-read "Account: " '("work" "personal") nil t nil nil "work"))
             (personal (equal account "personal"))
             ;; Personal claude/codex run under an isolated config home (real
             ;; account separation); opencode/omp auth via the shared gateway,
             ;; so `personal' there only files them under the Personal section.
             (metadata (when personal
                         (pcase backend
                           ('claude (list :config-home "~/.claude-personal"))
                           ('codex  (list :config-home "~/.codex-personal"))
                           (_ (list :section 'personal)))))
             (wf-dir (agents-workflow-directory wf))
             (base-dir (let ((dir-choice (completing-read
                                          "Directory: "
                                          (list (abbreviate-file-name wf-dir) "Other directory...")
                                          nil t nil nil (abbreviate-file-name wf-dir))))
                          (if (equal dir-choice "Other directory...")
                              (read-directory-name "Agent directory: "
                                                   (if personal "~/Documents/personal/"
                                                     "~/Documents/work/"))
                            (expand-file-name dir-choice))))
             (result (agents-workflow--prompt-worktree base-dir name))
             (agent-dir (car result))
             (wt-path (cdr result)))
        (let ((agent (make-agents-workflow-agent
                      :name name :type 'interactive :status 'idle
                      :backend backend
                      :directory agent-dir
                      :worktree-path wt-path
                      :metadata metadata)))
          (setf (agents-workflow-agents wf)
                (append (agents-workflow-agents wf) (list agent)))
          (agents-workflow--start-agent agent wf)
          (agents-workflow--persist-workflow wf-name)
          (claude-dashboard-refresh-all)
          (message "Added and started %s %s agent %s%s"
                   account backend-str name
                   (if wt-path (format " (worktree: %s)" (file-name-nondirectory (directory-file-name wt-path))) "")))))))

(defun agents-workflow--encode-project-path (path)
  "Encode PATH the way Claude Code stores it under ~/.claude/projects/.
Replaces \"/\", \".\", and \"_\" with \"-\".  E.g.
/Users/foo.bar/baz_qux -> -Users-foo-bar-baz-qux, matching Claude
Code's filesystem-safe scheme."
  (replace-regexp-in-string "[/._]" "-"
                            (directory-file-name (expand-file-name path))))

(defun agents-workflow--clone-session-files (old-id new-id project-dir)
  "Copy Claude Code session OLD-ID's transcript + tool-results to NEW-ID.
PROJECT-DIR is the agent's working directory (used to derive the
~/.claude/projects/<encoded>/ path).  Rewrites the inline `sessionId'
field on each JSONL line so Claude Code's --resume picks up the new id.
Returns the new transcript path, or signals an error if the source
transcript is missing."
  (let* ((projects-root (expand-file-name "~/.claude/projects"))
         (encoded (agents-workflow--encode-project-path project-dir))
         (project-path (expand-file-name encoded projects-root))
         (old-jsonl (expand-file-name (concat old-id ".jsonl") project-path))
         (new-jsonl (expand-file-name (concat new-id ".jsonl") project-path))
         (old-dir (expand-file-name old-id project-path))
         (new-dir (expand-file-name new-id project-path)))
    (unless (file-exists-p old-jsonl)
      (error "Cannot fork: transcript %s not found" old-jsonl))
    ;; Rewrite sessionId field on each line as we copy
    (with-temp-buffer
      (insert-file-contents old-jsonl)
      (goto-char (point-min))
      (while (re-search-forward (format "\"sessionId\":\"%s\"" (regexp-quote old-id)) nil t)
        (replace-match (format "\"sessionId\":\"%s\"" new-id) t t))
      (write-region (point-min) (point-max) new-jsonl))
    ;; Copy sibling per-session dir (tool-results) if it exists
    (when (file-directory-p old-dir)
      (copy-directory old-dir new-dir t t t))
    new-jsonl))

(defun agents-workflow--panel-fork-agent (wf-name row-id)
  "Fork agent ROW-ID in workflow WF-NAME (clone session, share worktree).
Creates a sibling agent named <ROW-ID>-fork-N whose conversation
continues from the source session, then starts it in the same directory.

Per-backend fork mechanism:
- claude:   copy + rewrite the Claude Code transcript to a new UUID, and
            preset that id via --session-id.
- opencode: capture the source ses_... id and let OpenCode mint a forked
            session via `opencode --session <src> --fork'.
- omp:      resume the source session via `omp --resume <src>'; omp
            writes new turns to a new session file, preserving the original.
- codex:    launch `codex fork <src>' to create an independent session."
  (when-let* ((wf (agents-workflow--get wf-name))
              (src (agents-workflow--find-agent-by-name wf row-id)))
    (unless (eq (agents-workflow-agent-type src) 'interactive)
      (user-error "Fork only supported for interactive agents"))
    (let* ((backend (agents-workflow-agent-backend src))
           (src-dir (agents-workflow-agent-directory src)))
      (unless (and src-dir (file-directory-p src-dir))
        (user-error "Source agent's directory does not exist: %s\n\
Fix the workflow .eld file before forking — the cloned agent would
inherit the same broken path and produce an empty buffer"
                    src-dir))
      ;; Resolve the source session id.  For opencode/omp it may not be
      ;; captured yet (resolved lazily), so try a capture first.
      (when (and (memq backend '(opencode omp))
                  (not (agents-workflow-agent-session-id src)))
        (cond
         ((eq backend 'opencode)
          (agents-workflow--opencode-capture-session-id src src-dir))
         ((eq backend 'omp)
          (agents-workflow--omp-capture-session-id src src-dir))))
      (let ((src-id (agents-workflow-agent-session-id src)))
        (unless src-id
          (user-error "Source agent has no session-id yet — complete a turn first"))
        ;; Default to the next free fork-N name; let the user override.
        (let* ((existing (mapcar #'agents-workflow-agent-name
                                 (agents-workflow-agents wf)))
               (n 1)
               (default-name (format "%s-fork-%d" row-id n)))
          (while (member default-name existing)
            (setq n (1+ n)
                  default-name (format "%s-fork-%d" row-id n)))
          (let ((fork-name (read-string
                            (format "Fork name (default %s): " default-name)
                            nil nil default-name)))
            (when (string-empty-p fork-name)
              (setq fork-name default-name))
            (when (member fork-name existing)
              (user-error "Agent %s already exists" fork-name))
            (let* ((dir src-dir)
                   ;; claude presets the forked id; opencode lets the CLI
                   ;; mint it, so the new agent starts with no session-id.
                   (new-id (when (eq backend 'claude)
                             (agents-workflow--generate-uuid)))
                   (agent (make-agents-workflow-agent
                           :name fork-name
                           :type 'interactive
                           :backend backend
                           :status 'idle
                           :directory dir
                           :session-id new-id
                           :worktree-path (agents-workflow-agent-worktree-path src)
                           :extra-directories (agents-workflow-agent-extra-directories src))))
              (pcase backend
                ('codex
                 ;; Keep the source separate from session-id, including
                 ;; across saves/restarts before the first completion push.
                 (setf (agents-workflow-agent-metadata agent)
                       (plist-put
                        (copy-tree (agents-workflow-agent-metadata src))
                        :codex-fork-source src-id)))
                ('claude
                 (agents-workflow--clone-session-files src-id new-id dir))
                ('opencode
                  ;; One-shot: start-opencode-interactive launches
                  ;; `--session <src-id> --fork'.
                  (puthash agent src-id agents-workflow--opencode-fork-pending))
                ('omp
                  ;; omp has no native fork flag.  Resume the source
                  ;; session with `--resume <src-id>' — omp creates a
                  ;; new session file, so the original is preserved
                  ;; (effectively a fork).  If this proves not to fork
                  ;; correctly, fall back to file-copy + --resume.
                  (puthash agent src-id agents-workflow--omp-fork-pending)))
              (setf (agents-workflow-agents wf)
                    (append (agents-workflow-agents wf) (list agent)))
              (agents-workflow--start-agent agent wf)
              (agents-workflow--persist-workflow wf-name)
              (claude-dashboard-refresh-all)
              (message "Forked %s -> %s (from session %s)"
                       row-id fork-name
                       (substring src-id 0 (min 12 (length src-id)))))))))))

(defun agents-workflow--restart-agent-with-dirs (agent workflow)
  "Kill and restart AGENT, preserving session-id with updated --add-dir flags."
  ;; Codex agents may not have captured their id yet (it's resolved lazily,
  ;; not on a launch timer).  Resolve it now from the live session's rollout
  ;; — before the kill below — so the relaunch resumes instead of starting
  ;; a fresh conversation.
  (pcase (agents-workflow-agent-backend agent)
    ('codex (agents-workflow--codex-capture-session-id
             agent (agents-workflow-agent-directory agent)))
     ('opencode (agents-workflow--opencode-capture-session-id
                 agent (agents-workflow-agent-directory agent)))
     ('omp (agents-workflow--omp-capture-session-id
            agent (agents-workflow-agent-directory agent))))
  (let ((buf (agents-workflow-agent-buffer agent)))
    ;; Kill existing buffer/process
    (when (and buf (buffer-live-p buf))
      (let ((proc (get-buffer-process buf)))
        (when (and proc (process-live-p proc))
          (kill-process proc)))
      (kill-buffer buf))
    (setf (agents-workflow-agent-buffer agent) nil)
    (setf (agents-workflow-agent-status agent) 'idle)
    ;; Relaunch — session-id is preserved so --resume will be used
    (agents-workflow--start-agent agent workflow)))

(defun agents-workflow--panel-insert-directory (wf-name row-id)
  "Add an extra directory to agent ROW-ID in workflow WF-NAME.
Prompts for directory and optional worktree, then restarts the agent
with the new --add-dir flag if it is running."
  (if-let ((agent (agents-workflow--panel-find-agent wf-name row-id)))
      (let* ((wf (agents-workflow--get wf-name))
             (wf-dir (agents-workflow-directory wf))
             (base-dir (let ((dir-choice (completing-read
                                           "Add directory: "
                                           (list (abbreviate-file-name wf-dir) "Other directory...")
                                           nil t nil nil "Other directory...")))
                         (if (equal dir-choice "Other directory...")
                             (read-directory-name "Directory: " "~/Documents/work/")
                           (expand-file-name dir-choice))))
             (result (agents-workflow--prompt-worktree base-dir
                       (agents-workflow-agent-name agent)))
             (agent-dir (car result))
             (wt-path (cdr result))
             (entry (list :directory agent-dir :worktree-path wt-path)))
        ;; Append to extra-directories
        (setf (agents-workflow-agent-extra-directories agent)
              (append (agents-workflow-agent-extra-directories agent) (list entry)))
        ;; Restart if running
        (when (and (agents-workflow-agent-buffer agent)
                   (buffer-live-p (agents-workflow-agent-buffer agent)))
          (agents-workflow--restart-agent-with-dirs agent wf))
        (agents-workflow--persist-workflow wf-name)
        (claude-dashboard-refresh-all)
        (message "Added %s to %s%s"
                 (file-name-nondirectory (directory-file-name agent-dir))
                 (agents-workflow-agent-name agent)
                 (if wt-path " (worktree)" "")))
    (message "No agent selected")))

(defun agents-workflow--panel-remove-extra-dir (wf-name agent-name index)
  "Remove extra directory at INDEX from agent AGENT-NAME in workflow WF-NAME."
  (when-let* ((wf (agents-workflow--get wf-name))
              (agent (agents-workflow--find-agent-by-name wf agent-name)))
    (let* ((extras (agents-workflow-agent-extra-directories agent))
           (entry (nth index extras))
           (dir-name (file-name-nondirectory
                      (directory-file-name (plist-get entry :directory)))))
      (when (y-or-n-p (format "Remove %s from %s? " dir-name agent-name))
        (setf (agents-workflow-agent-extra-directories agent)
              (append (cl-subseq extras 0 index)
                      (cl-subseq extras (1+ index))))
        ;; Restart if running
        (when (and (agents-workflow-agent-buffer agent)
                   (buffer-live-p (agents-workflow-agent-buffer agent)))
          (agents-workflow--restart-agent-with-dirs agent wf))
        (agents-workflow--persist-workflow wf-name)
        (claude-dashboard-refresh-all)
        (message "Removed %s from %s" dir-name agent-name)))))

(defun agents-workflow--panel-rename-agent (wf-name row-id)
  "Rename agent ROW-ID in workflow WF-NAME."
  (if-let ((agent (agents-workflow--panel-find-agent wf-name row-id)))
      (let* ((old-name (agents-workflow-agent-name agent))
             (new-name (read-string (format "Rename %s to: " old-name) old-name)))
        (unless (or (string-empty-p new-name) (equal new-name old-name))
          (when-let ((wf (agents-workflow--get wf-name)))
            (dolist (trigger (agents-workflow-triggers wf))
              (when (equal (plist-get trigger :from) old-name)
                (plist-put trigger :from new-name))))
          (setf (agents-workflow-agent-name agent) new-name)
          ;; Best-effort buffer rename — don't let errors block the
          ;; dashboard refresh that follows.
          (ignore-errors
            (when-let ((buf (agents-workflow-agent-buffer agent)))
              (when (buffer-live-p buf)
                (let* ((dir (claude-code--extract-directory-from-buffer-name
                             (buffer-name buf)))
                       (new-buf-name (format "*claude:%s:%s*" dir new-name)))
                  (with-current-buffer buf
                    (rename-buffer new-buf-name t))))))
          (agents-workflow--persist-workflow wf-name)
          (claude-dashboard-refresh-all)
          ;; Restore cursor to the renamed row
          (claude-dashboard--goto-row new-name)
          (message "Renamed %s to %s" old-name new-name)))
    (message "Agent %s not found" row-id)))

(defun agents-workflow--panel-kill-agent (wf-name row-id)
  "Kill agent ROW-ID's buffer/process but keep it in the workflow.
The agent remains in the dashboard showing as idle (sleep icon)."
  (if-let ((wf (agents-workflow--get wf-name)))
      (if-let ((agent (agents-workflow--find-agent-by-name wf row-id)))
          (when (y-or-n-p (format "Kill agent %s? " row-id))
            (agents-workflow--kill-agent agent)
            (agents-workflow--remove-title-watcher agent)
            (claude-dashboard-refresh-all)
            (message "Killed agent %s (still in dashboard, relaunch with RET → s)" row-id))
        (message "Agent %s not found" row-id))
    (message "Workflow %s not found" wf-name)))

(defun agents-workflow--persist-workflow (wf-name)
  "Persist WF-NAME's definition (.eld) and session state (.state.eld) to disk.
Logs a warning on failure rather than signalling, so callers in the
panel-action path don't leave the dashboard half-updated when a save
fails (e.g. read-only filesystem)."
  (condition-case err
      (progn
        (agents-workflow-save wf-name)
        (agents-workflow-save-state wf-name))
    (error
     (message "Warning: workflow %s mutated in memory but save failed: %s"
              wf-name (error-message-string err)))))

(defun agents-workflow--panel-delete-agent (wf-name row-id)
  "Remove agent ROW-ID from workflow WF-NAME without killing its buffer."
  (if-let ((wf (agents-workflow--get wf-name)))
      (if-let ((agent (agents-workflow--find-agent-by-name wf row-id)))
          (when (y-or-n-p (format "Remove agent %s from workflow? " row-id))
            ;; Cancel timer if any
            (when-let ((timer (agents-workflow-agent-timer agent)))
              (cancel-timer timer))
            ;; Kill autonomous process (but not the buffer)
            (when-let ((proc (agents-workflow-agent-process agent)))
              (when (process-live-p proc)
                (kill-process proc)))
            ;; Remove title watcher from buffer
            (agents-workflow--remove-title-watcher agent)
            ;; Unlink buffer from agent (keep the buffer alive)
            (setf (agents-workflow-agent-buffer agent) nil)
            ;; Remove agent from workflow's agent list
            (setf (agents-workflow-agents wf)
                  (cl-remove agent (agents-workflow-agents wf) :test #'eq))
            (agents-workflow--persist-workflow wf-name)
            (claude-dashboard-refresh-all)
            (message "Removed agent %s" row-id))
        ;; Agent not in list (stale dashboard row) — refresh to clear it
        (claude-dashboard-refresh-all)
        (message "Agent %s already removed, refreshing dashboard" row-id))
    (message "Workflow %s not found" wf-name)))

(defun agents-workflow--dashboard-header-line (workflow)
  "Build a header-line string for WORKFLOW with name, state, dir, branch, context."
  (let* ((name (agents-workflow-name workflow))
         (state (agents-workflow-state workflow))
         (dir (agents-workflow-directory workflow))
         (ctx (agents-workflow-context-file workflow))
         (short-dir (abbreviate-file-name dir))
         (folder-icon (condition-case nil (all-the-icons-material "folder_open") (error "")))
         (doc-icon (condition-case nil (all-the-icons-material "description") (error "")))
         (sep (propertize "  │  " 'face '(:foreground "#585b70"))))
    (concat
     "  "
     (propertize name 'face '(:foreground "#cdd6f4" :weight bold))
     "  "
     (agents-workflow--state-badge state)
     sep
     (propertize (format "%s %s" folder-icon short-dir) 'face '(:foreground "#9399b2"))
     (when ctx
       (concat
        sep
        (propertize (format "%s %s" doc-icon (file-name-nondirectory ctx))
                    'face '(:foreground "#f5c2e7")))))))

(defun agents-workflow-dashboard (&optional workflow-name)
  "Open the composable dashboard for WORKFLOW-NAME.
If WORKFLOW-NAME is nil, prompt from registered workflows."
  (interactive)
  (let* ((name (or workflow-name
                   (completing-read "Workflow: "
                                   (hash-table-keys agents-workflow--registry)
                                   nil t)))
         (wf (agents-workflow--get name)))
    (unless wf (error "No workflow named %s" name))
    (let* ((has-personal (cl-some #'agents-workflow--agent-personal-p
                                  (agents-workflow-agents wf)))
           (panels (if has-personal
                       ;; Split into Work + Personal sections
                       (list (agents-workflow-agents-panel wf 'work)
                             (agents-workflow-agents-panel wf 'personal))
                     (list (agents-workflow-agents-panel wf)))))
      ;; Add optional panels listed in the workflow definition
      (dolist (panel-name (agents-workflow--panel-names (agents-workflow-panels wf)))
        (when-let ((entry (alist-get panel-name agents-workflow-panel-registry
                                     nil nil #'equal)))
          (let ((constructor (car entry))
                (feature (cdr entry)))
            ;; Auto-require the feature so deferred packages get loaded
            (unless (fboundp constructor)
              (require feature nil t))
            (when (fboundp constructor)
              (setq panels (append panels (list (funcall constructor))))))))
      (pop-to-buffer
       (claude-dashboard-create
        :name name
        :header (lambda () (agents-workflow--dashboard-header-line wf))
        :panels panels)))))

(defun agents-workflow--extract-session-name (buffer)
  "Extract the Claude Code session name from BUFFER's name.
Returns the instance name (e.g. \"worker-1\") or nil."
  (when (buffer-live-p buffer)
    (claude-code--extract-instance-name-from-buffer-name
     (buffer-name buffer))))

(defun agents-workflow--extract-session-id-from-process (buffer)
  "Extract Claude Code session-id from BUFFER's process arguments.
Looks for --session-id or --resume followed by a UUID argument.
If --resume has no UUID (bare resume), looks up the most recent
session file from Claude's project storage."
  (when (and (buffer-live-p buffer) (get-buffer-process buffer))
    (let* ((args (process-command (get-buffer-process buffer)))
           (uuid-re "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{12\\}\\'")
           (id nil)
           (bare-resume nil))
      ;; First try to find explicit UUID in process args
      (let ((a args))
        (while (and a (not id))
          (when (member (car a) '("--session-id" "--resume"))
            (if (and (cadr a) (string-match-p uuid-re (cadr a)))
                (setq id (cadr a))
              ;; Bare --resume (no UUID or next arg is another flag)
              (when (equal (car a) "--resume")
                (setq bare-resume t))))
          (setq a (cdr a))))
      ;; For bare --resume, find the most recent session file
      (when (and bare-resume (not id))
        (when-let* ((dir (claude-code--extract-directory-from-buffer-name
                          (buffer-name buffer)))
                    (abs-dir (directory-file-name (expand-file-name dir)))
                    (slug (replace-regexp-in-string "[/.]" "-" abs-dir))
                    (sessions-dir (expand-file-name slug "~/.claude/projects/"))
                    (_ (file-directory-p sessions-dir))
                    (jsonls (directory-files sessions-dir t "\\.jsonl\\'"))
                    (sorted (sort jsonls
                                  (lambda (a b)
                                    (time-less-p
                                     (file-attribute-modification-time (file-attributes b))
                                     (file-attribute-modification-time (file-attributes a))))))
                    (newest (file-name-sans-extension (file-name-nondirectory (car sorted)))))
          (when (string-match-p uuid-re newest)
            (setq id newest))))
      id)))

(defun agents-workflow--kill-agent (agent)
  "Kill AGENT's process, buffer, and unlink everything."
  ;; Kill autonomous process
  (when-let ((proc (agents-workflow-agent-process agent)))
    (when (process-live-p proc)
      (kill-process proc)))
  (when-let ((timer (agents-workflow-agent-timer agent)))
    (cancel-timer timer)
    (setf (agents-workflow-agent-timer agent) nil))
  ;; Kill linked buffer (interactive agents)
  (when-let ((buf (agents-workflow-agent-buffer agent)))
    (when (buffer-live-p buf)
      ;; Explicitly kill the process before the buffer — some CLI
      ;; tools (omp) catch SIGHUP from kill-buffer and survive as
      ;; orphans, continuing to respawn MCP servers etc.
      (when-let ((proc (get-buffer-process buf)))
        (set-process-query-on-exit-flag proc nil)
        (when (process-live-p proc)
          (kill-process proc))))
    (when (buffer-live-p buf)
      (kill-buffer buf)))
  (setf (agents-workflow-agent-status agent) 'idle)
  (setf (agents-workflow-agent-process agent) nil)
  (setf (agents-workflow-agent-buffer agent) nil))

;;;; Autonomous agent execution

(defcustom agents-workflow-claude-program "claude"
  "Path to the Claude CLI program."
  :type 'string
  :group 'agents-workflow)

(defun agents-workflow--build-prompt (agent context)
  "Build prompt for AGENT using CONTEXT.
If agent has a prompt-template, format it with CONTEXT.
Otherwise use CONTEXT directly."
  (if-let ((template (agents-workflow-agent-prompt-template agent)))
      (format template context)
    context))

(defun agents-workflow--parse-output (output)
  "Parse OUTPUT as JSON, falling back to raw string."
  (condition-case nil
      (json-read-from-string output)
    (error output)))

(defun agents-workflow--enqueue-autonomous (agent task)
  "Add TASK to AGENT's queue.
If agent is idle, run immediately."
  (if (eq (agents-workflow-agent-status agent) 'idle)
      (agents-workflow--run-autonomous agent task)
    (setf (agents-workflow-agent-queue agent)
          (append (agents-workflow-agent-queue agent) (list task)))))

(defun agents-workflow--process-queue (agent workflow)
  "Process next item in AGENT's queue within WORKFLOW."
  (when-let ((next-task (pop (agents-workflow-agent-queue agent))))
    (agents-workflow--run-autonomous agent next-task workflow)))

(defun agents-workflow--build-claude-autonomous-args (agent prompt)
  "Build CLI args for AGENT running PROMPT via Claude backend."
  (let ((args (list "--print" prompt "--output-format" "json"))
        (system-prompt (agents-workflow-agent-system-prompt agent)))
    (when system-prompt
      (setq args (append (list "--system-prompt" system-prompt) args)))
    args))

(defun agents-workflow--build-codex-autonomous-args (_agent prompt)
  "Build CLI args for _AGENT running PROMPT via Codex backend.
Note: autonomous codex execution is not yet supported through devbox.
This is a placeholder that launches an interactive session."
  (list prompt))

(defun agents-workflow--parse-codex-output (output)
  "Parse Codex JSONL OUTPUT, extracting the last turn.completed event."
  (condition-case nil
      (let ((lines (split-string (string-trim output) "\n" t))
            (result nil))
        (dolist (line lines)
          (condition-case nil
              (let ((obj (json-read-from-string line)))
                (when (equal (alist-get 'type obj) "turn.completed")
                  (setq result obj)))
            (error nil)))
        (or result output))
    (error output)))

(defun agents-workflow--run-autonomous (agent &optional prompt workflow)
  "Run AGENT with PROMPT as a background Claude process.
WORKFLOW is used for emitting completion events."
  (when (and (agents-workflow-agent-process agent)
             (process-live-p (agents-workflow-agent-process agent)))
    (if prompt
        (progn
          (setf (agents-workflow-agent-queue agent)
                (append (agents-workflow-agent-queue agent) (list prompt)))
          (cl-return-from agents-workflow--run-autonomous))
      (message "Agent %s already running" (agents-workflow-agent-name agent))
      (cl-return-from agents-workflow--run-autonomous)))

  (let* ((actual-prompt (if prompt
                            (agents-workflow--build-prompt agent prompt)
                          (agents-workflow-agent-prompt-template agent)))
         (backend (agents-workflow-agent-backend agent))
         (buf-name (format " *agents-workflow:%s:output*"
                           (agents-workflow-agent-name agent)))
         (output-buffer (get-buffer-create buf-name))
         (backend-args
          (pcase backend
            ('codex (agents-workflow--build-codex-autonomous-args agent actual-prompt))
            (_ (agents-workflow--build-claude-autonomous-args agent actual-prompt))))
         (program (if (eq backend 'codex)
                      (agents-workflow--agent-codex-program agent)
                    (agents-workflow--backend-program backend)))
         (args (append (agents-workflow--backend-base-switches backend) backend-args))
         (default-directory (agents-workflow-agent-directory agent)))

    ;; Clear output buffer
    (with-current-buffer output-buffer (erase-buffer))

    ;; Update agent state
    (setf (agents-workflow-agent-status agent) 'running)
    (setf (agents-workflow-agent-last-activity agent) (float-time))
    (setf (agents-workflow-agent-buffer agent) output-buffer)

    ;; Start process with workflow/agent env vars for Databricks integration
    (let* ((process-environment
            (append `(,(format "CLAUDE_WORKFLOW=%s"
                               (if workflow (agents-workflow-name workflow) ""))
                      ,(format "CLAUDE_AGENT=%s"
                               (agents-workflow-agent-name agent)))
                    process-environment))
           (proc (apply #'start-process
                        (format "agents-workflow-%s"
                                (agents-workflow-agent-name agent))
                        output-buffer
                        program
                        args)))

      (setf (agents-workflow-agent-process agent) proc)

      ;; Process filter — capture intermediate output for dashboard
      (set-process-filter
       proc
       (lambda (process output)
         ;; Append to output buffer (default behavior)
         (when (buffer-live-p (process-buffer process))
           (with-current-buffer (process-buffer process)
             (goto-char (point-max))
             (insert output)))
         ;; Update last-output with tail of accumulated output
         (when (buffer-live-p (process-buffer process))
           (let ((tail (with-current-buffer (process-buffer process)
                         (let ((end (point-max)))
                           (string-trim
                            (buffer-substring-no-properties
                             (max (point-min) (- end 200)) end))))))
             (unless (string-empty-p tail)
               (setf (agents-workflow-agent-last-output agent) tail)
               (setf (agents-workflow-agent-last-activity agent) (float-time)))))))

      ;; Timeout timer
      (let ((timeout-timer
             (run-at-time (agents-workflow-agent-timeout agent) nil
                          (lambda ()
                            (when (process-live-p proc)
                              (kill-process proc)
                              (setf (agents-workflow-agent-status agent) 'error)
                              (setf (agents-workflow-agent-last-output agent)
                                    "Timed out"))))))

        ;; Sentinel
        (set-process-sentinel
         proc
         (lambda (process _event)
           (cancel-timer timeout-timer)
           (let* ((exit-code (process-exit-status process))
                  (raw-output (with-current-buffer (process-buffer process)
                                (buffer-string)))
                  (parsed (pcase backend
                            ('codex (agents-workflow--parse-codex-output raw-output))
                            (_ (agents-workflow--parse-output raw-output)))))

             ;; Update agent
             (setf (agents-workflow-agent-process agent) nil)
             (setf (agents-workflow-agent-last-activity agent) (float-time))

             (if (= exit-code 0)
                 (progn
                   (setf (agents-workflow-agent-status agent) 'idle)
                   (setf (agents-workflow-agent-last-output agent)
                         (if (stringp parsed)
                             (string-trim
                              (substring parsed 0
                                         (min (length parsed) 200)))
                           (json-encode parsed)))
                   (when workflow
                     (agents-workflow--emit
                      workflow
                      `(:event agent-complete
                        :agent ,(agents-workflow-agent-name agent)
                        :output ,parsed
                        :exit-code 0))))
               (progn
                 (setf (agents-workflow-agent-status agent) 'error)
                 (setf (agents-workflow-agent-last-output agent)
                       (format "Exit %d: %s"
                               exit-code (string-trim raw-output)))
                 (when workflow
                   (agents-workflow--emit
                    workflow
                    `(:event agent-error
                      :agent ,(agents-workflow-agent-name agent)
                      :output ,raw-output
                      :exit-code ,exit-code)))))

             ;; Process queue
             (when workflow
               (agents-workflow--process-queue agent workflow)))))))))

;;;; Interactive agent integration

(defcustom agents-workflow-lazy-start nil
  "When non-nil, `agents-workflow-start' does not auto-spawn agents.
Agents stay asleep (no Claude/Codex process, no eat buffer) until
the user explicitly visits them via `RET' / double-click on the
dashboard row, which prompts to relaunch.

Use this to keep RAM/CPU footprint low when you want the dashboard
visible but only need a couple of the listed agents active right now.
The workflow's optional dashboard panels (databricks, jira, github,
etc.) still refresh on their normal timers — only agent processes are
deferred."
  :type 'boolean
  :group 'agents-workflow)

(defcustom agents-workflow-last-output-lines 100
  "Number of lines to extract from interactive agent buffer as last output."
  :type 'integer
  :group 'agents-workflow)

(defun agents-workflow--extract-last-output (buffer n-lines)
  "Extract last N-LINES from BUFFER, stripping ANSI escape codes."
  (with-current-buffer buffer
    (let* ((end (point-max))
           (start (save-excursion
                    (goto-char end)
                    (forward-line (- n-lines))
                    (point)))
           (raw (buffer-substring-no-properties start end)))
      (replace-regexp-in-string "\033\\[[0-9;]*[a-zA-Z]" "" raw))))

(defun agents-workflow--extract-last-assistant-message (json-data)
  "Extract the last_assistant_message field from JSON-DATA string.
Returns the message text, or nil if not found or parse error."
  (when (and json-data (not (string-empty-p json-data)))
    (condition-case nil
        (let* ((parsed (json-read-from-string json-data))
               (text (alist-get 'last_assistant_message parsed)))
          (when (and text (stringp text) (not (string-empty-p text)))
            text))
      (error nil))))

(defun agents-workflow--find-agent-by-buffer (workflow buffer-name)
  "Find the agent in WORKFLOW whose buffer matches BUFFER-NAME."
  (cl-find-if
   (lambda (agent)
     (and (agents-workflow-agent-buffer agent)
          (equal (buffer-name (agents-workflow-agent-buffer agent))
                 buffer-name)))
   (agents-workflow-agents workflow)))

(defun agents-workflow--find-agent-by-name (workflow name)
  "Find agent in WORKFLOW by NAME."
  (cl-find name (agents-workflow-agents workflow)
           :key #'agents-workflow-agent-name :test #'equal))

(defun agents-workflow--handle-claude-event (event)
  "Handle an event from `claude-code-event-hook'.
EVENT is a plist with :type, :buffer-name, and :json-data."
  (let ((buffer-name (plist-get event :buffer-name))
        (type (format "%s" (plist-get event :type))))
    (maphash
     (lambda (_name wf)
       (when-let ((agent (agents-workflow--find-agent-by-buffer wf buffer-name)))
         (pcase type
           ("stop"
            ;; Extract last assistant message directly from the hook JSON
            (let ((text (agents-workflow--extract-last-assistant-message
                         (plist-get event :json-data))))
              (when text
                (setf (agents-workflow-agent-last-output agent) text))
              (agents-workflow--mark-agent-waiting agent wf)))
           ("notification"
            (agents-workflow--mark-agent-waiting agent wf)))))
     agents-workflow--registry)))

(defun agents-workflow--handle-bell (_terminal)
  "After-advice for `claude-code--notify'.
Detects when Claude finishes responding (bell rings) and updates agent status.
_TERMINAL is the eat terminal parameter (ignored)."
  (let ((buf-name (buffer-name)))
    (maphash
     (lambda (_name wf)
       (when (eq (agents-workflow-state wf) 'running)
         (when-let ((agent (agents-workflow--find-agent-by-buffer wf buf-name)))
           (agents-workflow--mark-agent-waiting agent wf))))
     agents-workflow--registry)))

(defun agents-workflow--mark-agent-waiting (agent workflow)
  "Mark AGENT as waiting and emit worker-waiting event in WORKFLOW.
Last-output is set exclusively by the stop hook via
`agents-workflow--extract-last-assistant-message'."
  (setf (agents-workflow-agent-status agent) 'waiting)
  (setf (agents-workflow-agent-last-activity agent) (float-time))
  (agents-workflow--emit workflow
                        `(:event worker-waiting
                          :agent ,(agents-workflow-agent-name agent)
                          :output ,(agents-workflow-agent-last-output agent))))

(defun agents-workflow--handle-send-command (result)
  "After-advice for `claude-code--do-send-command'.
RESULT is the return value (the buffer or nil)."
  (when result
    (let ((buffer-name (buffer-name result)))
      (agents-workflow--mark-agent-running-by-buffer buffer-name)))
  result)

(defun agents-workflow--handle-eat-input (_terminal string)
  "After-advice for `eat-term-send-string'.
Detects when a Return key is sent in a Claude workflow buffer,
marking the agent as running.  _TERMINAL is ignored.  STRING is
the text sent to the terminal."
  (when (and (string-match-p "\r\\|\n" string)
             (claude-code--buffer-p (current-buffer)))
    ;; Only for Claude buffers — codex status is handled by
    ;; codex-cli-status-change-functions (fired from codex-cli--send-command).
    (agents-workflow--mark-agent-running-by-buffer (buffer-name))))

(defun agents-workflow--mark-agent-running-by-buffer (buffer-name)
  "Mark the workflow agent associated with BUFFER-NAME as running."
  (maphash
   (lambda (_name wf)
     (when (eq (agents-workflow-state wf) 'running)
       (when-let ((agent (agents-workflow--find-agent-by-buffer wf buffer-name)))
         (setf (agents-workflow-agent-status agent) 'running)
         (setf (agents-workflow-agent-last-activity agent) (float-time))
         (agents-workflow--emit wf
                               `(:event worker-running
                                 :agent ,(agents-workflow-agent-name agent))))))
   agents-workflow--registry))

(defun agents-workflow--handle-codex-status (buffer status)
  "Handle codex/opencode status change in BUFFER to STATUS.
STATUS is `idle' or `working'.  Updates the corresponding agent's
visible status regardless of whether its workflow is running (matching
the Claude title-watcher in `agents-workflow--handle-title-change', so
the dashboard shows live status for codex/opencode agents even in a
stopped workflow).  Trigger emission stays gated on a running workflow."
  (when (buffer-live-p buffer)
    (let ((buffer-name (buffer-name buffer)))
      (maphash
       (lambda (_name wf)
         (when-let ((agent (agents-workflow--find-agent-by-buffer
                            wf buffer-name)))
           (let ((running (eq (agents-workflow-state wf) 'running)))
              (pcase status
                ('idle
                 (setf (agents-workflow-agent-status agent) 'waiting)
                 (setf (agents-workflow-agent-last-activity agent) (float-time))
                 ;; Last Output is delivered by the turn-end PUSH
                 ;; (codex `notify' / opencode plugin -> the
                 ;; `agents-workflow-handle-*-reply' receivers), not pulled
                 ;; here.  The pull helpers remain as an on-demand fallback.
                 ;; For omp, the hook push may not fire if the event API
                 ;; differs, so trigger the async capture as a fallback.
                 (when (eq (agents-workflow-agent-backend agent) 'omp)
                   (agents-workflow--omp-capture-last-message-async agent))
                 (when running
                  (agents-workflow--emit wf
                    `(:event worker-waiting
                      :agent ,(agents-workflow-agent-name agent)))))
               ('working
                (setf (agents-workflow-agent-status agent) 'running)
                (setf (agents-workflow-agent-last-activity agent) (float-time))
                (when running
                  (agents-workflow--emit wf
                    `(:event worker-running
                      :agent ,(agents-workflow-agent-name agent)))))))))
       agents-workflow--registry))))

(add-hook 'codex-cli-status-change-functions #'agents-workflow--handle-codex-status)
;; OpenCode reuses the same generic buffer->agent status handler as codex
;; (it maps (BUFFER STATUS) to the owning agent; nothing codex-specific).
(add-hook 'opencode-cli-status-change-functions #'agents-workflow--handle-codex-status)
;; omp reuses the same generic buffer->agent status handler as codex
;; (it maps (BUFFER STATUS) to the owning agent; nothing codex-specific).
(add-hook 'omp-cli-status-change-functions #'agents-workflow--handle-codex-status)

;;;; Workflow lifecycle

(defvar agents-workflow--title-idle-pattern "✳"
  "String in the terminal title that indicates Claude is idle/waiting.
Claude Code CLI sets the terminal title via OSC 0 sequences.
A spinner character (⠂, ⠐, etc.) means Claude is working; the ✳
character means Claude has finished and is waiting for input.")

(defun agents-workflow--install-title-watcher (agent)
  "Install an eat title-change handler on AGENT's buffer.
For claude backend: detects idle via terminal title (✳ pattern).
For codex backend: status detection is handled by
`codex-cli-status-change-functions' hook, installed automatically
by `codex-cli--start'.  This function is a no-op for codex."
  (let ((idle-pattern (agents-workflow--backend-get
                       (agents-workflow-agent-backend agent)
                       :title-idle-pattern)))
    (when idle-pattern
      (when-let ((buf (agents-workflow-agent-buffer agent)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when (bound-and-true-p eat-terminal)
              (eat-term-set-parameter eat-terminal 'set-title-function
                (lambda (_terminal title)
                  (agents-workflow--handle-title-change
                   agent buf title idle-pattern))))))))))

(defun agents-workflow--remove-title-watcher (agent)
  "Remove the eat title-change handler from AGENT's buffer.
Called during workflow stop to prevent the watcher from resetting
the agent status after it has been set to idle."
  (when-let ((buf (agents-workflow-agent-buffer agent)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (bound-and-true-p eat-terminal)
          (condition-case nil
              (eat-term-set-parameter eat-terminal 'set-title-function
                #'ignore)
            (args-out-of-range nil)))))))

(defun agents-workflow--handle-title-change (agent _buf title &optional idle-pattern)
  "Handle a terminal title change for AGENT with buffer _BUF.
TITLE is the new terminal title.  IDLE-PATTERN is the string that
indicates the CLI is idle/waiting (defaults to the global pattern)."
  (let ((pattern (or idle-pattern agents-workflow--title-idle-pattern)))
    (cond
     ;; Title contains idle marker → CLI is done, waiting for input
     ((string-match-p pattern title)
      (unless (eq (agents-workflow-agent-status agent) 'waiting)
        (setf (agents-workflow-agent-status agent) 'waiting)
        (setf (agents-workflow-agent-last-activity agent) (float-time))
        (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
          (agents-workflow--emit wf
            `(:event worker-waiting
              :agent ,(agents-workflow-agent-name agent)
              :output ,(agents-workflow-agent-last-output agent))))))
     ;; Title has spinner or other content → CLI is working
     ((not (string-empty-p title))
      (when (memq (agents-workflow-agent-status agent) '(idle waiting))
        (setf (agents-workflow-agent-status agent) 'running)
        (setf (agents-workflow-agent-last-activity agent) (float-time))
        (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
          (agents-workflow--emit wf
            `(:event worker-running
              :agent ,(agents-workflow-agent-name agent)))))))))

(defun agents-workflow--find-workflow-for-agent (agent)
  "Find the workflow that owns AGENT by scanning the registry."
  (let ((found nil))
    (maphash (lambda (_name wf)
               (when (memq agent (agents-workflow-agents wf))
                 (setq found wf)))
             agents-workflow--registry)
    found))

(defun agents-workflow--extra-dir-switches (agent)
  "Return list of --add-dir switches for AGENT's extra directories."
  (apply #'append
         (mapcar (lambda (ed)
                   (list "--add-dir" (plist-get ed :directory)))
                 (agents-workflow-agent-extra-directories agent))))

(defcustom agents-workflow-personal-gws-config-dir "~/.config/gws-personal"
  "Google Workspace CLI (`gws') config dir for personal agents.
When non-nil, personal agents (see `agents-workflow--agent-personal-p')
launch with GOOGLE_WORKSPACE_CLI_CONFIG_DIR pointed here, so their `gws'
calls (Gmail, Calendar, Drive, …) use the personal Google account rather
than the work one.  Set to nil to leave `gws' on its default."
  :type '(choice (const :tag "Disable" nil) directory)
  :group 'agents-workflow)

(defcustom agents-workflow-personal-omp-profile "personal"
  "omp profile name for personal omp agents.
When non-nil, personal omp agents (see `agents-workflow--agent-personal-p')
launch with OMP_PROFILE set to this, so omp uses an isolated profile under
`~/.omp/profiles/<name>/' — its own auth, config, models, MCP servers, and
sessions — separate from the default (work) `~/.omp/agent/'.  Set to nil to
leave omp on the default profile."
  :type '(choice (const :tag "Disable" nil) string)
  :group 'agents-workflow)

(defcustom agents-workflow-personal-codex-program nil
  "Codex CLI program for personal codex agents.
When non-nil and executable, codex agents whose metadata sets
`:config-home' (a personal account home such as ~/.codex-personal) launch
this program instead of `codex-cli-program', so a personal Codex install
can run alongside a separately managed (work) one.  Nil, or a path that is
not executable, falls back to `codex-cli-program'."
  :type '(choice (const :tag "Use `codex-cli-program'" nil) file)
  :group 'agents-workflow)

(defun agents-workflow--agent-codex-program (agent)
  "Return the Codex CLI program to launch for AGENT.
A codex AGENT with a `:config-home' uses
`agents-workflow-personal-codex-program' when that is set and executable;
every other agent uses `codex-cli-program'."
  (let ((personal (and agents-workflow-personal-codex-program
                       (eq (agents-workflow-agent-backend agent) 'codex)
                       (plist-get (agents-workflow-agent-metadata agent)
                                  :config-home)
                       (expand-file-name
                        agents-workflow-personal-codex-program))))
    (if (and personal (file-executable-p personal))
        personal
      codex-cli-program)))

(defun agents-workflow--agent-account-env (agent)
  "Return extra `process-environment' entries to run AGENT under a chosen account.
For claude/codex agents whose metadata sets `:config-home' (e.g.
\"~/.claude-personal\"), isolate auth/config/session history to that home via
CLAUDE_CONFIG_DIR / CODEX_HOME so a personal account runs alongside the
default (work) one.  Personal omp agents instead get OMP_PROFILE (=
`agents-workflow-personal-omp-profile'), isolating auth/config/models/MCP/
sessions under `~/.omp/profiles/<name>/'; opencode auths via the shared
gateway and is unaffected.  For ANY personal agent
\(`agents-workflow--agent-personal-p'), also point the `gws' CLI at
`agents-workflow-personal-gws-config-dir' via GOOGLE_WORKSPACE_CLI_CONFIG_DIR,
so Gmail/Calendar/Drive use the personal Google account.  Returns nil when
none applies."
  (let ((env nil)
        (md (agents-workflow-agent-metadata agent))
        (backend (agents-workflow-agent-backend agent))
        (personal (agents-workflow--agent-personal-p agent)))
    ;; claude/codex isolate via a config-home directory.
    (when-let ((home (plist-get md :config-home)))
      (let ((path (expand-file-name home)))
        (pcase backend
          ('claude (push (format "CLAUDE_CONFIG_DIR=%s" path) env))
          ('codex  (push (format "CODEX_HOME=%s" path) env)))))
    ;; omp isolates via a named profile (not a directory).
    (when (and (eq backend 'omp) personal agents-workflow-personal-omp-profile)
      (push (format "OMP_PROFILE=%s" agents-workflow-personal-omp-profile) env))
    ;; Personal Google account for gws (any personal agent, any backend).
    (when (and personal agents-workflow-personal-gws-config-dir)
      (push (format "GOOGLE_WORKSPACE_CLI_CONFIG_DIR=%s"
                    (expand-file-name agents-workflow-personal-gws-config-dir))
            env))
    env))

(defun agents-workflow--start-claude-interactive (agent)
  "Start interactive AGENT by creating a claude-code.el eat terminal.
Uses the agent name as the instance name, bypassing the interactive prompt.
If the agent has a session-id, resumes that session with --resume."
  (require 'claude-code)
  (let* ((dir (agents-workflow-agent-directory agent))
         (default-directory dir)
         (instance-name (agents-workflow-agent-name agent))
         (existing (when (fboundp 'claude-code--find-claude-buffers-for-directory)
                     (claude-code--find-claude-buffers-for-directory dir)))
         (matching (cl-find-if
                    (lambda (buf)
                      (equal (claude-code--extract-instance-name-from-buffer-name
                              (buffer-name buf))
                             instance-name))
                    existing)))
    (if matching
        ;; Reuse existing buffer with same instance name
        (setf (agents-workflow-agent-buffer agent) matching)
      ;; Create new instance with predetermined name
      (let* ((session-id (agents-workflow-agent-session-id agent))
             (buffer-name (claude-code--buffer-name instance-name))
             (extra-switches
              (cond
               ;; Resume existing session
               (session-id (list "--resume" session-id))
               ;; New session: assign a UUID so we can save it later
               (t (let ((new-id (agents-workflow--generate-uuid)))
                    (setf (agents-workflow-agent-session-id agent) new-id)
                    (list "--session-id" new-id)))))
             (system-prompt (or (agents-workflow-agent-system-prompt agent)
                               (agents-workflow--convention-system-prompt
                                instance-name)))
             (add-dir-switches (agents-workflow--extra-dir-switches agent))
             (program-switches (append claude-code-program-switches
                                       extra-switches
                                       add-dir-switches
                                       (when system-prompt
                                         (list "--system-prompt" system-prompt
                                               "--dangerously-skip-permissions"))))
             (process-adaptive-read-buffering nil)
             (wf (agents-workflow--find-workflow-for-agent agent))
             (extra-env-variables
              (apply #'append
                     (mapcar (lambda (func)
                               (funcall func buffer-name dir))
                             claude-code-process-environment-functions)))
             (process-environment
              (append (agents-workflow--agent-account-env agent)
                      `(,(format "CLAUDE_BUFFER_NAME=%s" buffer-name)
                        ,(format "CLAUDE_WORKFLOW=%s"
                                 (if wf (agents-workflow-name wf) ""))
                        ,(format "CLAUDE_AGENT=%s" instance-name))
                      extra-env-variables
                      process-environment))
             (buffer (claude-code--term-make
                      claude-code-terminal-backend
                      buffer-name
                      claude-code-program
                      program-switches)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (claude-code--term-configure claude-code-terminal-backend)
            (claude-code--term-setup-keymap claude-code-terminal-backend)
            (claude-code--term-customize-faces claude-code-terminal-backend)
            (run-hooks 'claude-code-start-hook))
          (setf (agents-workflow-agent-buffer agent) buffer))))))

(defun agents-workflow--first-line (file)
  "Return the first line of FILE (reading at most 1 MB), or nil.
The cap keeps us from slurping a whole rollout while still capturing
Codex's session-meta line, which embeds the system prompt and can run
to tens of KB."
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents file nil 0 1048576)
      (buffer-substring-no-properties (point-min) (line-end-position)))))

(defun agents-workflow--codex-latest-session-id (dir)
  "Return the session id of the newest Codex rollout whose cwd is DIR.
Codex mints its own session id (unlike Claude's presettable
--session-id), so capture it post-hoc from the rollout files under
~/.codex/sessions.  Returns nil when no rollout matches DIR."
  (let ((root (expand-file-name "~/.codex/sessions"))
        (target (file-truename (expand-file-name dir))))
    (when (file-directory-p root)
      (let ((files (sort (directory-files-recursively
                          root "\\`rollout-.*\\.jsonl\\'")
                         (lambda (a b)
                           (time-less-p
                            (file-attribute-modification-time
                             (file-attributes b))
                            (file-attribute-modification-time
                             (file-attributes a)))))))
        (catch 'found
          (dolist (f files)
            (when-let* ((line (agents-workflow--first-line f))
                        (obj (ignore-errors (json-parse-string line)))
                        ((hash-table-p obj))
                        (payload (gethash "payload" obj))
                        ((hash-table-p payload))
                        (cwd (gethash "cwd" payload))
                        (sid (gethash "id" payload)))
              (when (equal (file-truename (expand-file-name cwd)) target)
                (throw 'found sid)))))))))

(defun agents-workflow--codex-capture-session-id (agent dir)
  "Return AGENT's recorded Codex session id without guessing from DIR.
Several terminals can share a directory and server.  Only an explicitly
routed notification can establish an initially unknown session."
  (ignore dir)
  (when (agents-workflow-agent-p agent)
    (agents-workflow-agent-session-id agent)))

(defun agents-workflow--opencode-capture-session-id (agent dir)
  "Resolve AGENT's OpenCode session id from the project session list for DIR.
Like the codex variant, resolved lazily at teardown (before a restart or
on quit) rather than on a launch timer.  No-op if AGENT already has a
session-id or none is found yet."
  (when (and (agents-workflow-agent-p agent)
             (not (agents-workflow-agent-session-id agent)))
    (when-let ((sid (opencode-cli--latest-session-id-for-dir dir)))
      (setf (agents-workflow-agent-session-id agent) sid)
      (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
        (agents-workflow--persist-workflow (agents-workflow-name wf))))))

(defun agents-workflow--omp-sibling-session-ids (agent)
  "Return the session-ids already claimed by AGENT's sibling omp agents.
Used so two omp agents sharing one worktree never bind to the same
session id (the collapse that `omp-cli--latest-session-id-for-dir'
caused when several agents lived in one directory)."
  (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
    (delq nil (mapcar (lambda (a)
                        (unless (eq a agent)
                          (agents-workflow-agent-session-id a)))
                      (agents-workflow-agents wf)))))

(defun agents-workflow--omp-capture-session-id (agent dir)
  "Resolve AGENT's omp session id from the sessions directory for DIR.
Teardown fallback (on quit / just before a restart) for the rare case
where the launch-time capture never bound an id.  Picks the newest
session for DIR that is NOT already claimed by a sibling agent, so
several omp agents sharing a worktree don't all collapse onto the single
newest file.  No-op if AGENT already has a session-id or none is free."
  (when (and (agents-workflow-agent-p agent)
             (not (agents-workflow-agent-session-id agent)))
    (let* ((siblings (agents-workflow--omp-sibling-session-ids agent))
           (sid (cl-loop for s in (omp-cli--session-list dir)
                         for id = (alist-get 'id s)
                         unless (member id siblings) return id)))
      (when sid
        (setf (agents-workflow-agent-session-id agent) sid)
        (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
          (agents-workflow--persist-workflow (agents-workflow-name wf)))))))

(defun agents-workflow--omp-schedule-session-capture (agent dir known-ids
                                                            &optional attempt)
  "Bind a freshly-launched omp AGENT to the NEW session that appears in DIR.
KNOWN-IDS is the set of session ids present just before launch.  omp mints
its own id at startup (no preset-id flag), so we poll a few times and claim
the oldest session id that is neither pre-existing nor already held by a
sibling agent, then persist.  This replaces the ambiguous \"newest session
in dir\" capture, which collapsed multiple omp agents sharing one worktree
onto a single id.  Gives up quietly after ~15s (the teardown fallback and
the turn-end hook remain as backstops)."
  (let ((attempt (or attempt 0)))
    (when (and (agents-workflow-agent-p agent)
               (not (agents-workflow-agent-session-id agent))
               (< attempt 10))
      (let* ((siblings (agents-workflow--omp-sibling-session-ids agent))
             (candidates
              (cl-remove-if (lambda (s)
                              (let ((id (alist-get 'id s)))
                                (or (member id known-ids)
                                    (member id siblings))))
                            (omp-cli--session-list dir))))
        (if candidates
            ;; Oldest unclaimed new session = the earliest-launched still
            ;; unbound agent's own session (session-list is newest-first).
            (let ((sid (alist-get 'id (car (last candidates)))))
              (setf (agents-workflow-agent-session-id agent) sid)
              (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
                (ignore-errors
                  (agents-workflow--persist-workflow (agents-workflow-name wf)))))
          (run-at-time 1.5 nil
                       #'agents-workflow--omp-schedule-session-capture
                       agent dir known-ids (1+ attempt)))))))

;;;; Last-output capture (the model's actual reply, at turn end)

(defun agents-workflow--last-sentence (text)
  "Return the last sentence of TEXT (whitespace-flattened), length-capped.
Used to render the tail of the model's reply in the Last Output column.
Falls back to the whole flattened string when no sentence break is found."
  (when (and text (not (string-empty-p (string-trim text))))
    (let* ((flat (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " text)))
           ;; Drop trailing terminators so the boundary search finds the one
           ;; BEFORE the final sentence, then slice the final sentence off the
           ;; original (keeping its own terminator).
           (body (replace-regexp-in-string "[.!?]+\\'" "" flat))
           (start 0)
           (idx nil)
           (sentence nil))
      ;; Only punctuation followed by whitespace separates sentences.
      ;; A dot inside a URL or filename must not reduce the reply to "md).".
      (while (string-match "[.!?] +" body start)
        (setq idx (match-end 0)
              start idx))
      (setq sentence (if idx (substring flat idx) flat))
      (if (> (length sentence) 200)
          (concat (substring sentence 0 200) "…")
        sentence))))

(defun agents-workflow--set-last-output-sentence (agent msg)
  "Store the last sentence of MSG as AGENT's last-output (if non-empty)."
  (let ((s (agents-workflow--last-sentence msg)))
    (when (and s (not (string-empty-p s)))
      (setf (agents-workflow-agent-last-output agent) s))))

(defun agents-workflow--codex-title-message-p (msg)
  "Return non-nil when MSG is a title-generation JSON object.
Codex's auxiliary title request can trigger the same notify command as
the main conversation.  Its single `title' field is metadata, not a reply."
  (when (stringp msg)
    (let ((obj (ignore-errors (json-parse-string msg))))
      (and (hash-table-p obj)
           (= (hash-table-count obj) 1)
           (stringp (gethash "title" obj))))))

(defun agents-workflow--codex-latest-rollout-file (dir)
  "Return the newest Codex rollout file whose cwd is DIR, or nil."
  (let ((root (expand-file-name "~/.codex/sessions"))
        (target (file-truename (expand-file-name dir))))
    (when (file-directory-p root)
      (let ((files (sort (directory-files-recursively
                          root "\\`rollout-.*\\.jsonl\\'")
                         (lambda (a b)
                           (time-less-p
                            (file-attribute-modification-time (file-attributes b))
                            (file-attribute-modification-time (file-attributes a)))))))
        (catch 'found
          (dolist (f files)
            (when-let* ((line (agents-workflow--first-line f))
                        (obj (ignore-errors (json-parse-string line)))
                        ((hash-table-p obj))
                        (payload (gethash "payload" obj))
                        ((hash-table-p payload))
                        (cwd (gethash "cwd" payload)))
              (when (equal (file-truename (expand-file-name cwd)) target)
                (throw 'found f)))))))))

(defun agents-workflow--codex-final-message-in-buffer ()
  "Return the latest final assistant message in the current rollout buffer."
  (catch 'found
    (dolist (line (nreverse (split-string (buffer-string) "\n" t)))
      (when-let* ((obj (ignore-errors (json-parse-string line)))
                  ((hash-table-p obj))
                  (p (gethash "payload" obj))
                  ((hash-table-p p)))
        (when (and (equal (gethash "role" p) "assistant")
                   (equal (gethash "type" p) "message")
                   (member (gethash "phase" p) '(nil "final_answer")))
          (let ((content (gethash "content" p)) (text ""))
            (when (vectorp content)
              (mapc (lambda (part)
                      (when (and (hash-table-p part)
                                 (stringp (gethash "text" part)))
                        (setq text (concat text (gethash "text" part)))))
                    content))
            (unless (or (string-empty-p (string-trim text))
                        (agents-workflow--codex-title-message-p text))
              (throw 'found text))))))))

(defun agents-workflow--codex-last-assistant-message
    (dir &optional session-id config-home)
  "Return the text of Codex's most recent assistant message for DIR, or nil.
When SESSION-ID is known, read only that session under CONFIG-HOME (default
CODEX_HOME or ~/.codex).  Otherwise use the newest rollout matching DIR.
Read progressively older history until a final reply is found, excluding
commentary and generated titles.  Support older rollouts without phases."
  (when-let ((file
              (if session-id
                  (let ((root (expand-file-name
                               "sessions" (or config-home (getenv "CODEX_HOME")
                                              "~/.codex"))))
                    (when (file-directory-p root)
                      (car (directory-files-recursively
                            root (concat (regexp-quote session-id)
                                         "\\.jsonl\\'")))))
                (agents-workflow--codex-latest-rollout-file dir))))
    (ignore-errors
      (with-temp-buffer
        (let* ((size (file-attribute-size (file-attributes file)))
               (bytes 262144)
               (start size)
               result)
          (while (and (not result) (> start 0))
            (setq start (max 0 (- size bytes)))
            (erase-buffer)
            (insert-file-contents file nil start size)
            (setq result (agents-workflow--codex-final-message-in-buffer)
                  bytes (* bytes 2)))
          result)))))

(defun agents-workflow--opencode-capture-last-message-async (agent)
  "Fetch AGENT's last OpenCode assistant message via `opencode export'
asynchronously, storing its last sentence as last-output and refreshing
the dashboard.  Async so the ~1-2s CLI spin-up never blocks Emacs."
  (let ((dir (agents-workflow-agent-directory agent)))
    (unless (agents-workflow-agent-session-id agent)
      (agents-workflow--opencode-capture-session-id agent dir))
    (when-let* ((sid (agents-workflow-agent-session-id agent))
                (prog (executable-find opencode-cli-program))
                ((and dir (file-directory-p dir))))
      (let ((out (generate-new-buffer " *aw-opencode-export*"))
            (err (generate-new-buffer " *aw-opencode-export-err*"))
            (default-directory (file-name-as-directory (expand-file-name dir))))
        (make-process
         :name "aw-opencode-export"
         :buffer out
         ;; Keep stderr ("Exporting session: …") out of the JSON buffer.
         :stderr err
         :noquery t
         :command (list prog "export" sid)
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (unwind-protect
                 (when (eq 0 (process-exit-status proc))
                   (let ((json (with-current-buffer out (buffer-string))))
                     (when-let ((msg (opencode-cli--export-last-assistant-text json)))
                       (agents-workflow--set-last-output-sentence agent msg)
                       (ignore-errors (claude-dashboard-refresh-all)))))
               (when (buffer-live-p out) (kill-buffer out))
                (when (buffer-live-p err) (kill-buffer err))))))))))

(defun agents-workflow--omp-capture-last-message-async (agent)
  "Fetch AGENT's last omp assistant message by reading the session JSONL
file asynchronously, storing its last sentence as last-output and
refreshing the dashboard.  Async so the file read never blocks Emacs."
  (let ((dir (agents-workflow-agent-directory agent)))
    (unless (agents-workflow-agent-session-id agent)
      (agents-workflow--omp-capture-session-id agent dir))
    (when-let* ((sid (agents-workflow-agent-session-id agent))
                ((and dir (file-directory-p dir)))
                (file (omp-cli--session-file-for-id dir sid)))
      (let ((out (generate-new-buffer " *aw-omp-export*"))
            (default-directory (file-name-as-directory (expand-file-name dir))))
        (make-process
         :name "aw-omp-export"
         :buffer out
         :noquery t
         :command (list "cat" file)
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (unwind-protect
                 (when (eq 0 (process-exit-status proc))
                   (let ((jsonl (with-current-buffer out (buffer-string))))
                     (when-let ((msg (omp-cli--export-last-assistant-text jsonl)))
                       (agents-workflow--set-last-output-sentence agent msg)
                       (ignore-errors (claude-dashboard-refresh-all)))))
                (when (buffer-live-p out) (kill-buffer out))))))))))

(defun agents-workflow--capture-last-message (agent)
  "Store AGENT's latest model reply (last sentence) as its last-output.
Pulls the real assistant message from the backend's session storage — not
the TUI — so the Last Output column shows the model's reply without chrome
\(token usage, model name, status bar).  Meant to run once per turn, on the
working->idle transition.  Codex reads its rollout synchronously; OpenCode
exports asynchronously.  A no-op for other backends (claude uses its Stop
hook)."
  (pcase (agents-workflow-agent-backend agent)
    ('codex
     (when-let* ((sid (agents-workflow-agent-session-id agent))
                 (msg (agents-workflow--codex-last-assistant-message
                      (agents-workflow-agent-directory agent)
                      sid
                      (plist-get (agents-workflow-agent-metadata agent)
                                 :config-home))))
       (agents-workflow--set-last-output-sentence agent msg)))
    ('opencode
     (agents-workflow--opencode-capture-last-message-async agent))
    ('omp
     (agents-workflow--omp-capture-last-message-async agent))))

;;;; Turn-end PUSH receivers (codex `notify' / opencode plugin -> emacsclient)
;;
;; These are the efficient, event-driven analog of Claude Code's Stop hook
;; (`claude-code-handle-hook'): instead of Emacs re-reading session storage,
;; the CLI pushes the finished reply to Emacs at turn end.  The JSON/text is
;; passed as a trailing emacsclient arg and arrives in `server-eval-args-left'.

(defun agents-workflow--find-agent-by-dir (dir backend)
  "Return the agent with BACKEND whose directory is DIR, or nil.
On collisions (e.g. forks sharing a dir) the last match wins."
  (let ((target (ignore-errors (file-truename (expand-file-name dir))))
        (found nil))
    (when target
      (maphash
       (lambda (_ wf)
         (dolist (a (agents-workflow-agents wf))
           (when (and (eq (agents-workflow-agent-backend a) backend)
                      (equal (ignore-errors
                               (file-truename
                                (expand-file-name (agents-workflow-agent-directory a))))
                             target))
             (setq found a))))
       agents-workflow--registry))
    found))

(defun agents-workflow--find-agent-by-session-id (sid)
  "Return the agent whose session-id is SID, or nil."
  (let ((found nil))
    (when (and sid (stringp sid) (not (string-empty-p sid)))
      (maphash
       (lambda (_ wf)
         (dolist (a (agents-workflow-agents wf))
           (when (equal (agents-workflow-agent-session-id a) sid)
             (setq found a))))
       agents-workflow--registry))
    found))

(defun agents-workflow--find-agent-globally (wf-name agent-name)
  "Return the agent named AGENT-NAME in workflow WF-NAME, or nil.
Routes turn-end pushes by the agent identity threaded through the launch
environment (AGENTS_WORKFLOW_NAME / AGENTS_WORKFLOW_AGENT).  Unlike matching
by directory, this is unambiguous when several agents share one worktree —
mirroring how Claude keys off CLAUDE_BUFFER_NAME."
  (when (and (stringp wf-name) (not (string-empty-p wf-name))
             (stringp agent-name) (not (string-empty-p agent-name)))
    (when-let ((wf (agents-workflow--get wf-name)))
      (agents-workflow--find-agent-by-name wf agent-name))))

(defun agents-workflow--mark-agent-idle-and-refresh (agent)
  "Mark AGENT as awaiting input (turn ended) and refresh the dashboard.
Emits `worker-waiting' only when the owning workflow is running."
  (setf (agents-workflow-agent-status agent) 'waiting)
  (setf (agents-workflow-agent-last-activity agent) (float-time))
  (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
    (when (eq (agents-workflow-state wf) 'running)
      (agents-workflow--emit wf
        `(:event worker-waiting
          :agent ,(agents-workflow-agent-name agent)))))
  (ignore-errors (claude-dashboard-refresh-all)))

(defun agents-workflow--codex-reply-owner (sid agent-name wf-name token)
  "Resolve SID using explicit AGENT-NAME, WF-NAME and launch TOKEN.
Without TOKEN, accept only a uniquely owned legacy session.  Never use
the shared daemon's environment or working directory to infer ownership."
  (let (owners)
    (when (and (stringp sid) (not (string-empty-p sid)))
      (maphash
       (lambda (_ wf)
         (dolist (agent (agents-workflow-agents wf))
           (when (and (eq (agents-workflow-agent-backend agent) 'codex)
                      (equal sid (agents-workflow-agent-session-id agent)))
             (cl-pushnew agent owners :test #'eq))))
       agents-workflow--registry)
      (if (and (stringp token) (not (string-empty-p token)))
          (when-let ((agent (agents-workflow--find-agent-globally
                            wf-name agent-name)))
            (when (and (eq (agents-workflow-agent-backend agent) 'codex)
                       (equal token
                              (plist-get (agents-workflow-agent-metadata agent)
                                         :codex-notify-token))
                       (or (null owners)
                           (and (null (cdr owners)) (eq (car owners) agent)))
                       (or (null (agents-workflow-agent-session-id agent))
                           (equal sid (agents-workflow-agent-session-id agent)))
                       (not (equal sid
                                   (plist-get
                                    (agents-workflow-agent-metadata agent)
                                    :codex-fork-source))))
              agent))
        (when (and (null (cdr owners)) (car owners)
                   (not (plist-get
                         (agents-workflow-agent-metadata (car owners))
                         :codex-notify-token)))
          (car owners))))))

(defun agents-workflow-handle-codex-reply
    (dir &optional agent-name wf-name token)
  "Receive a Codex `agent-turn-complete' notification for cwd DIR.
The event JSON (carrying `last-assistant-message') is passed as a trailing
emacsclient arg and popped from `server-eval-args-left'.  Routes to the
agent by its unique thread id, or explicit WF-NAME, AGENT-NAME and launch
TOKEN for a new session.  DIR and inherited environment are never used
to guess ownership.  Ignores title-generation notifications.  Stores the last
sentence and synchronizes the terminal and dashboard completion status."
  (ignore dir)
  (let ((json (when server-eval-args-left (pop server-eval-args-left))))
    (setq server-eval-args-left nil)
    (when-let* ((obj (ignore-errors (json-parse-string json)))
                ((hash-table-p obj))
                ((equal (gethash "type" obj) "agent-turn-complete"))
                (msg (gethash "last-assistant-message" obj))
                ((stringp msg))
                ((not (agents-workflow--codex-title-message-p msg)))
                (agent (or (agents-workflow--codex-reply-owner
                            (gethash "thread-id" obj) agent-name wf-name token)
                           (progn
                             (message
                              "Codex reply ignored: unknown or conflicting owner for %s"
                              (gethash "thread-id" obj))
                             nil)))
                ((eq (agents-workflow-agent-backend agent) 'codex)))
      (let ((sid (gethash "thread-id" obj)))
        (when (and (stringp sid) (not (string-empty-p sid))
                   (not (equal sid (agents-workflow-agent-session-id agent))))
          (setf (agents-workflow-agent-session-id agent) sid)
          (when (plist-get (agents-workflow-agent-metadata agent)
                           :codex-fork-source)
            (setf (agents-workflow-agent-metadata agent)
                  (map-delete (agents-workflow-agent-metadata agent)
                              :codex-fork-source)))
          (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
            (agents-workflow--persist-workflow (agents-workflow-name wf)))))
      (when (not (string-empty-p (string-trim msg)))
        (agents-workflow--set-last-output-sentence agent msg))
      ;; Keep this in sync with the dashboard.  Otherwise the next output
      ;; sees an already-working buffer and never emits worker-running.
      (when-let ((buffer (agents-workflow-agent-buffer agent)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (codex-cli--cancel-idle-timer)
            (setq agents-workflow--codex-reply-cache
                  (cons (agents-workflow-agent-session-id agent)
                        (agents-workflow-agent-last-output agent)))
            (setq codex-cli--status 'idle))))
      (agents-workflow--mark-agent-idle-and-refresh agent)))
  nil)

(defun agents-workflow-handle-opencode-reply (session-id dir &optional agent-name wf-name)
  "Receive an OpenCode `session.idle' push for SESSION-ID in cwd DIR.
The assistant reply text is passed as a trailing emacsclient arg and popped
from `server-eval-args-left'.  Routes to the agent by (WF-NAME, AGENT-NAME)
when the plugin supplies them — unambiguous with several opencode agents in
one worktree — then by SESSION-ID, then by DIR.  Tracks the agent's current
session-id, stores the reply's last sentence as last-output, marks it idle."
  (let ((text (when server-eval-args-left (pop server-eval-args-left))))
    (setq server-eval-args-left nil)
    (when-let ((agent (or (agents-workflow--find-agent-globally wf-name agent-name)
                          (agents-workflow--find-agent-by-session-id session-id)
                          (agents-workflow--find-agent-by-dir dir 'opencode))))
      ;; Always track the CURRENT live session id (not just backfill when
      ;; nil).  OpenCode can move an agent onto a new session; if we only
      ;; set it once, the stored id goes stale and quit/restart resumes the
      ;; wrong (old) session, orphaning the current one.  Persist on change
      ;; so the resume survives a full quit/restart.
      (when (and (stringp session-id) (not (string-empty-p session-id))
                 (not (equal (agents-workflow-agent-session-id agent) session-id)))
        (setf (agents-workflow-agent-session-id agent) session-id)
        (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
          (ignore-errors
            (agents-workflow--persist-workflow (agents-workflow-name wf)))))
      (when (and (stringp text) (not (string-empty-p (string-trim text))))
        (agents-workflow--set-last-output-sentence agent text))
      (agents-workflow--mark-agent-idle-and-refresh agent)))
  nil)

(defun agents-workflow-handle-omp-status (status dir &optional agent-name wf-name)
  "Receive an omp status push (STATUS is \"working\" or \"idle\") for cwd DIR.
Routes to the agent by (WF-NAME, AGENT-NAME) then by DIR, same as the
reply handler.  Sets the agent's status and refreshes the dashboard —
this is the deterministic signal from omp's --hook extension events
(before_provider_request → working, session.idle → idle), bypassing
screen-scraping entirely.  On the working→idle transition, also fires
the async last-message capture as a fallback in case the reply push
didn't arrive."
  (when-let ((agent (or (agents-workflow--find-agent-globally wf-name agent-name)
                        (agents-workflow--find-agent-by-dir dir 'omp))))
    (let ((sym (if (equal status "working") 'running 'waiting)))
      (when (and (eq sym 'waiting)
                 (eq (agents-workflow-agent-status agent) 'running))
        ;; working→idle transition: capture last output as fallback
        (agents-workflow--omp-capture-last-message-async agent))
      (unless (eq (agents-workflow-agent-status agent) sym)
        (setf (agents-workflow-agent-status agent) sym)
        (setf (agents-workflow-agent-last-activity agent) (float-time))
        (when-let ((buf (agents-workflow-agent-buffer agent)))
          (when (buffer-live-p buf)
            (with-current-buffer buf
              (setq omp-cli--status (if (eq sym 'running) 'working 'idle)))))
        (ignore-errors (claude-dashboard-refresh-all)))))
  nil)

(defun agents-workflow-handle-omp-reply (session-id dir &optional agent-name wf-name)
  "Receive an omp turn-end push for SESSION-ID in cwd DIR.
The assistant reply text is passed as a trailing emacsclient arg and popped
from `server-eval-args-left'.  Routes to the agent by (WF-NAME, AGENT-NAME)
when the hook supplies them — unambiguous with several omp agents in one
worktree — then by SESSION-ID, then by DIR.  Tracks the agent's current
session-id, stores the reply's last sentence as last-output, marks it idle."
  (let ((text (when server-eval-args-left (pop server-eval-args-left))))
    (setq server-eval-args-left nil)
    (when-let ((agent (or (agents-workflow--find-agent-globally wf-name agent-name)
                          (agents-workflow--find-agent-by-session-id session-id)
                          (agents-workflow--find-agent-by-dir dir 'omp))))
      ;; Always track the CURRENT live session id (not just backfill when
      ;; nil).  omp can move an agent onto a new session; if we only set
      ;; it once, the stored id goes stale and quit/restart resumes the
      ;; wrong (old) session, orphaning the current one.  Persist on change
      ;; so the resume survives a full quit/restart.
      (when (and (stringp session-id) (not (string-empty-p session-id))
                 (not (equal (agents-workflow-agent-session-id agent) session-id)))
        (setf (agents-workflow-agent-session-id agent) session-id)
        (when-let ((wf (agents-workflow--find-workflow-for-agent agent)))
          (ignore-errors
            (agents-workflow--persist-workflow (agents-workflow-name wf)))))
      (when (and (stringp text) (not (string-empty-p (string-trim text))))
        (agents-workflow--set-last-output-sentence agent text))
      (agents-workflow--mark-agent-idle-and-refresh agent)))
  nil)

(defun agents-workflow--start-codex-interactive (agent)
  "Start interactive AGENT by creating a Codex eat terminal.
If AGENT has a session-id, resume that Codex session via the `resume'
subcommand.  Pending forks use `fork <source-id>'; otherwise launch fresh.
The completion notification records the fork's own session-id and clears
the pending source.  Until then, keep the source in metadata so restarting
cannot accidentally resume the original conversation."
  (let* ((dir (agents-workflow-agent-directory agent))
         (instance-name (agents-workflow-agent-name agent))
         (existing (codex-cli--find-buffers-for-directory dir))
         (matching (cl-find-if
                    (lambda (buf)
                      (equal (codex-cli--extract-instance-name
                              (buffer-name buf))
                             instance-name))
                    existing)))
    (if matching
        (setf (agents-workflow-agent-buffer agent) matching)
      (let* ((fork-src (plist-get (agents-workflow-agent-metadata agent)
                                 :codex-fork-source))
             (session-id (agents-workflow-agent-session-id agent))
             ;; `resume <id>' is a subcommand; the base global switches
             ;; (sandbox, --no-alt-screen) legitimately precede it.
             (resume-switches (cond
                               (fork-src (list "fork" fork-src))
                               (session-id (list "resume" session-id))))
             (wf (agents-workflow--find-workflow-for-agent agent))
             (notify-token (agents-workflow--generate-uuid))
             (notify-command
              (vector agents-workflow--codex-notify-program "--route"
                      (if wf (agents-workflow-name wf) "") instance-name
                      notify-token))
             ;; Keep environment hints for other integrations, but route
             ;; notifications through per-thread config, not daemon env.
             (process-environment
              (append (agents-workflow--agent-account-env agent)
                      (list (format "AGENTS_WORKFLOW_AGENT=%s" instance-name)
                            (format "AGENTS_WORKFLOW_NAME=%s"
                                    (if wf (agents-workflow-name wf) "")))
                      process-environment))
             (buffer
              (progn
                (setf (agents-workflow-agent-metadata agent)
                      (plist-put (copy-sequence
                                  (agents-workflow-agent-metadata agent))
                                 :codex-notify-token notify-token))
                (let ((codex-cli-program
                       (agents-workflow--agent-codex-program agent)))
                  (codex-cli--start
                   dir instance-name
                   (append (list "-c" (concat "notify="
                                             (json-serialize notify-command)))
                           resume-switches))))))
        (when buffer
          (setf (agents-workflow-agent-buffer agent) buffer)
          (when wf
            (agents-workflow--persist-workflow (agents-workflow-name wf)))
          (let ((system-prompt (or (agents-workflow-agent-system-prompt agent)
                                   (agents-workflow--convention-system-prompt
                                    instance-name))))
            (when (and system-prompt (not fork-src))
              (run-at-time 3 nil
                           (lambda ()
                             (when (buffer-live-p buffer)
                               (codex-cli--send-command system-prompt buffer)))))))))))

(defvar agents-workflow--opencode-fork-pending (make-hash-table :test 'eq)
  "Map of AGENT struct -> source session id awaiting a one-shot fork launch.
`agents-workflow--panel-fork-agent' populates this for OpenCode agents;
`agents-workflow--start-opencode-interactive' consumes it exactly once,
  launching `opencode --session <src> --fork' so OpenCode mints a fresh
  forked session (whose own id is captured lazily at teardown).")

(defun agents-workflow--start-opencode-interactive (agent)
  "Start interactive AGENT by creating an OpenCode eat terminal.
Launch semantics, in order:
- Fork-pending (set by `agents-workflow--panel-fork-agent'): launch
  `opencode --session <src-id> --fork' once, then clear the marker.
- Has session-id: resume it via `--session <id>'.
- Otherwise: launch fresh (OpenCode mints its own ses_... id, resolved
  lazily at teardown, mirroring codex)."
  (let* ((dir (agents-workflow-agent-directory agent))
         (instance-name (agents-workflow-agent-name agent))
         (existing (opencode-cli--find-buffers-for-directory dir))
         (matching (cl-find-if
                    (lambda (buf)
                      (equal (opencode-cli--extract-instance-name
                              (buffer-name buf))
                             instance-name))
                    existing)))
    (if matching
        (setf (agents-workflow-agent-buffer agent) matching)
      (let* ((fork-src (gethash agent agents-workflow--opencode-fork-pending))
             (session-id (agents-workflow-agent-session-id agent))
             (launch-switches
              (cond
               (fork-src (list "--session" fork-src "--fork"))
               (session-id (list "--session" session-id))
               (t nil)))
             (wf (agents-workflow--find-workflow-for-agent agent))
             ;; Thread agent identity into the env so the opencode plugin
             ;; (running inside this opencode process) can route the
             ;; session.idle push back to THIS agent even when several share
             ;; a worktree (the Claude CLAUDE_BUFFER_NAME pattern).
             (process-environment
              (append (list (format "AGENTS_WORKFLOW_AGENT=%s" instance-name)
                            (format "AGENTS_WORKFLOW_NAME=%s"
                                    (if wf (agents-workflow-name wf) "")))
                      process-environment))
             (buffer (opencode-cli--start dir instance-name launch-switches)))
        (when fork-src
          (remhash agent agents-workflow--opencode-fork-pending))
        (when buffer
          (setf (agents-workflow-agent-buffer agent) buffer)
          (let ((system-prompt (or (agents-workflow-agent-system-prompt agent)
                                   (agents-workflow--convention-system-prompt
                                    instance-name))))
            (when system-prompt
              (run-at-time 3 nil
                           (lambda ()
                             (when (buffer-live-p buffer)
                               (opencode-cli--send-command system-prompt buffer)))))))))))

(defvar agents-workflow--omp-fork-pending (make-hash-table :test 'eq)
  "Map of AGENT struct -> source session id awaiting a one-shot fork launch.
`agents-workflow--panel-fork-agent' populates this for omp agents;
`agents-workflow--start-omp-interactive' consumes it exactly once,
launching `omp --fork <src>' so omp mints a NEW session branched from the
source (fresh id + parentSession lineage); the source is left untouched.
Resume, by contrast, keeps the same id and appends — using it here (the
original bug) made the fork silently SHARE the source's session.")

(defun agents-workflow--start-omp-interactive (agent)
  "Start interactive AGENT by creating an omp eat terminal.
Launch semantics, in order:
- Fork-pending (set by `agents-workflow--panel-fork-agent'): launch
  `omp --fork <src-id>' once (minting a NEW branched session), then
  clear the marker.
- Has session-id: resume it via `--resume <id>'.
- Otherwise: launch fresh.
Both fork and fresh mint a new session id, claimed at launch by
`agents-workflow--omp-schedule-session-capture'; resume keeps its id."
  (let* ((dir (agents-workflow-agent-directory agent))
         (instance-name (agents-workflow-agent-name agent))
         (existing (omp-cli--find-buffers-for-directory dir))
         (matching (cl-find-if
                    (lambda (buf)
                      (equal (omp-cli--extract-instance-name
                              (buffer-name buf))
                             instance-name))
                    existing)))
    (if matching
        (setf (agents-workflow-agent-buffer agent) matching)
      (let* ((fork-src (gethash agent agents-workflow--omp-fork-pending))
             (session-id (agents-workflow-agent-session-id agent))
             ;; A fresh launch AND a fork both mint a NEW omp session id
             ;; (resume keeps the existing one).  Snapshot the dir's existing
             ;; session ids so we can claim the new one per-agent, instead of
             ;; the ambiguous "newest in dir".
             (mint-new (or fork-src (not session-id)))
             (pre-ids (when mint-new
                        (mapcar (lambda (s) (alist-get 'id s))
                                (omp-cli--session-list dir))))
             (launch-switches
              (cond
               ;; `--fork' branches a NEW session from the source (fresh id +
               ;; parentSession lineage).  `--resume' would instead SHARE the
               ;; source's session and append to it — that is not a fork.
               (fork-src (list "--fork" fork-src))
               (session-id (list "--resume" session-id))
               (t nil)))
             (wf (agents-workflow--find-workflow-for-agent agent))
             ;; Thread agent identity into the env so the omp hook
             ;; (running inside this omp process) can route the
             ;; turn-end push back to THIS agent even when several share
             ;; a worktree (the Claude CLAUDE_BUFFER_NAME pattern).
             (process-environment
              (append (list (format "AGENTS_WORKFLOW_AGENT=%s" instance-name)
                            (format "AGENTS_WORKFLOW_NAME=%s"
                                    (if wf (agents-workflow-name wf) "")))
                      process-environment))
              ;; Load the agents-workflow hook so turn-end replies are
              ;; pushed to Emacs (mirrors the opencode plugin).
              (hook-path (expand-file-name
                           "omp-plugin/agents-workflow-omp-hook.ts"
                           (file-name-directory
                            (locate-library "agents-workflow"))))
              (launch-switches
               (if (and hook-path (file-exists-p hook-path))
                   (append launch-switches (list "--hook" hook-path))
                 launch-switches))
             (buffer (omp-cli--start dir instance-name launch-switches)))
        (when fork-src
          (remhash agent agents-workflow--omp-fork-pending))
        (when buffer
          (setf (agents-workflow-agent-buffer agent) buffer)
          ;; Claim this agent's own newly-minted session id at launch (fresh
          ;; or fork).  On a fork the agent may still hold the SOURCE's id;
          ;; clear it so capture binds the new branched session, not the
          ;; source (which it also excludes as a sibling id).
          (when mint-new
            (when fork-src
              (setf (agents-workflow-agent-session-id agent) nil))
            (run-at-time 2 nil
                         #'agents-workflow--omp-schedule-session-capture
                         agent dir pre-ids 0))
          (let ((system-prompt (or (agents-workflow-agent-system-prompt agent)
                                   (agents-workflow--convention-system-prompt
                                    instance-name))))
            (when system-prompt
              (run-at-time 3 nil
                           (lambda ()
                             (when (buffer-live-p buffer)
                                (omp-cli--send-command system-prompt buffer)))))))))))

(defun agents-workflow--resolve-context-file (workflow)
  "Return the absolute path to WORKFLOW's context file, or nil."
  (when-let ((cf (agents-workflow-context-file workflow)))
    (let ((path (if (file-name-absolute-p cf)
                    cf
                  (expand-file-name cf (agents-workflow-directory workflow)))))
      (when (file-exists-p path) path))))

(defun agents-workflow--read-context-file (workflow)
  "Read and return the contents of WORKFLOW's context file, or nil."
  (when-let ((path (agents-workflow--resolve-context-file workflow)))
    (with-temp-buffer
      (insert-file-contents path)
      (buffer-string))))

(defun agents-workflow--send-context-to-agent (agent workflow)
  "Send WORKFLOW's context file contents to interactive AGENT.
Sends as the first message after a delay for terminal init."
  (when-let ((content (agents-workflow--read-context-file workflow)))
    (let ((buf (agents-workflow-agent-buffer agent))
          (msg (format "Read and internalize this workflow context. Do NOT take any action yet, just acknowledge you've read it.\n\n%s" content)))
      (when (and buf (buffer-live-p buf))
        ;; Delay to let the eat terminal finish initializing
        (run-at-time 3 nil
                     (lambda ()
                       (when (buffer-live-p buf)
                         (agents-workflow--send-to-interactive
                          agent buf msg))))))))

;;; --- Inter-agent communication ---

(defvar agents-workflow--pending-asks nil
  "List of pending ask requests.
Each entry is (TARGET-NAME . REQUESTER-NAME).")

(defun agents-workflow--deliver-ask-response (workflow event)
  "Trigger action: deliver response from ask target back to requester.
Checks `agents-workflow--pending-asks' for a matching request,
sends the response, and removes the one-shot entry."
  (let* ((target-name (plist-get event :agent))
         (output (plist-get event :output))
         (pending (assoc target-name agents-workflow--pending-asks)))
    (when pending
      (let* ((requester-name (cdr pending))
             (requester (agents-workflow--find-agent-by-name
                         workflow requester-name)))
        ;; Remove one-shot entry
        (setq agents-workflow--pending-asks
              (delq pending agents-workflow--pending-asks))
        ;; Also remove the one-shot trigger
        (setf (agents-workflow-triggers workflow)
              (cl-remove-if
               (lambda (tr)
                 (and (eq (plist-get tr :on) 'worker-waiting)
                      (equal (plist-get tr :from) target-name)
                      (eq (plist-get tr :do)
                          #'agents-workflow--deliver-ask-response)))
               (agents-workflow-triggers workflow)))
        ;; Send response to requester
        (when-let ((buf (and requester
                             (agents-workflow-agent-buffer requester))))
          (when (buffer-live-p buf)
            (let ((msg (format "Response from %s:\n\n%s"
                               target-name (or output "(no output)"))))
              (agents-workflow--send-to-interactive
               requester buf msg))))))))

(defun agents-workflow-ask-agent (target-name question &optional requester-name)
  "Send QUESTION to agent TARGET-NAME, deliver response to REQUESTER-NAME.
If REQUESTER-NAME is nil, just sends the question without routing the
response back.  Returns a status message.

Designed to be called from agents via emacsclient:
  emacsclient -e \\='(agents-workflow-ask-agent
    \"worker\" \"What is X?\" \"slack-monitor\")\\='"
  (let ((wf nil) (target nil))
    ;; Find the workflow and target agent
    (maphash (lambda (_name w)
               (when-let ((a (agents-workflow--find-agent-by-name w target-name)))
                 (setq wf w target a)))
             agents-workflow--registry)
    (unless target
      (error "Agent %s not found" target-name))
    (let ((buf (agents-workflow-agent-buffer target)))
      (unless (and buf (buffer-live-p buf))
        (error "Agent %s has no buffer" target-name))
      ;; Set up one-shot trigger for response delivery
      (when requester-name
        (push (cons target-name requester-name) agents-workflow--pending-asks)
        (setf (agents-workflow-triggers wf)
              (append (agents-workflow-triggers wf)
                      (list `(:on worker-waiting
                              :from ,target-name
                              :do ,#'agents-workflow--deliver-ask-response)))))
      ;; Send the question
      (agents-workflow--send-to-interactive target buf question)
      (format "Question sent to %s%s"
              target-name
              (if requester-name
                  (format ", response will be routed to %s" requester-name)
                "")))))

(defun agents-workflow--start-agent (agent &optional workflow)
  "Start AGENT based on its type.
If WORKFLOW is provided, send its context file to the agent on startup."
  (pcase (agents-workflow-agent-type agent)
    ('interactive
     (pcase (agents-workflow-agent-backend agent)
       ('claude (agents-workflow--start-claude-interactive agent))
       ('codex  (agents-workflow--start-codex-interactive agent))
        ('opencode (agents-workflow--start-opencode-interactive agent))
        ('omp (agents-workflow--start-omp-interactive agent))
        (_ (error "Unknown backend: %s" (agents-workflow-agent-backend agent))))
     (agents-workflow--install-title-watcher agent)
     ;; Offer to send shared context file unless agent has its own system prompt
     (when (and workflow
                (not (agents-workflow-agent-system-prompt agent))
                (not (agents-workflow--convention-system-prompt
                      (agents-workflow-agent-name agent)))
                (agents-workflow--resolve-context-file workflow))
       (run-at-time 1 nil
                    (lambda ()
                      (when (y-or-n-p
                             (format "Send context file to %s? "
                                     (agents-workflow-agent-name agent)))
                        (agents-workflow--send-context-to-agent agent workflow))))))
    ('autonomous
     ;; Record startup time so dashboard doesn't show "never"
     (setf (agents-workflow-agent-last-activity agent) (float-time))
     ;; Start polling timer if interval is set
     (if-let ((interval (agents-workflow-agent-interval agent)))
         (progn
           (setf (agents-workflow-agent-status agent) 'polling)
           (let ((wf-name (agents-workflow-agent-directory agent)))
             (ignore wf-name)
             (setf (agents-workflow-agent-timer agent)
                   (run-at-time interval interval
                                (lambda ()
                                  ;; Find workflow by scanning registry for this agent
                                  (maphash
                                   (lambda (_name wf)
                                     (when (memq agent (agents-workflow-agents wf))
                                       (agents-workflow--emit
                                        wf `(:event timer-fired
                                             :agent ,(agents-workflow-agent-name agent)))
                                       (agents-workflow--run-autonomous agent nil wf)))
                                   agents-workflow--registry))))))
       ;; No interval — event-driven agent, stays idle until triggered
       (setf (agents-workflow-agent-status agent) 'idle)))))

(defun agents-workflow-start (&optional workflow-name)
  "Start workflow WORKFLOW-NAME.
Launches agents, registers hooks, opens dashboard."
  (interactive
   (list (completing-read "Start workflow: "
                          (hash-table-keys agents-workflow--registry) nil t)))
  (let ((wf (agents-workflow--get workflow-name)))
    (unless wf (error "No workflow named %s" workflow-name))
    (when (eq (agents-workflow-state wf) 'running)
      (error "Workflow %s is already running" workflow-name))

    ;; Ensure claude-code is loaded before starting agents
    (require 'claude-code)

    ;; Register hooks/advice. `claude-code-event-hook` is registered at load
    ;; time (see end of file) so Stop-hook payloads still land in `last-output`
    ;; when no workflow is running.
    (advice-add 'claude-code--do-send-command :filter-return
                #'agents-workflow--handle-send-command)
    (advice-add 'claude-code--notify :after
                #'agents-workflow--handle-bell)
    (advice-add 'eat-term-send-string :after
                #'agents-workflow--handle-eat-input)

    ;; Load saved session state if available
    (agents-workflow-load-state workflow-name)

    ;; Start agents — unless lazy-start is set, in which case agents stay
    ;; asleep until the user visits a row in the dashboard (which prompts
    ;; to relaunch via `--panel-visit-agent').
    (if agents-workflow-lazy-start
        (message "Workflow %s started (lazy: %d agents asleep — RET on a row to launch)"
                 workflow-name (length (agents-workflow-agents wf)))
      (dolist (agent (agents-workflow-agents wf))
        (agents-workflow--start-agent agent wf)))

    ;; Set state
    (setf (agents-workflow-state wf) 'running)
    (setf (agents-workflow-paused wf) nil)

    ;; Open dashboard
    (agents-workflow-dashboard workflow-name)
    (message "Workflow %s started" workflow-name)))

(defun agents-workflow-stop (&optional workflow-name)
  "Stop workflow WORKFLOW-NAME.
Kills autonomous agents, cancels timers, unlinks interactive agents."
  (interactive
   (list (completing-read "Stop workflow: "
                          (hash-table-keys agents-workflow--registry) nil t)))
  (let ((wf (agents-workflow--get workflow-name)))
    (unless wf (error "No workflow named %s" workflow-name))

    ;; Save session state and workflow definition before stopping
    (condition-case err
        (progn
          (agents-workflow-save-state workflow-name)
          (agents-workflow-save workflow-name))
      (error (message "Warning: could not save for %s: %s"
                      workflow-name (error-message-string err))))

    ;; Stop agents (with stale-struct guard)
    (condition-case _err
        (dolist (agent (agents-workflow-agents wf))
          (pcase (agents-workflow-agent-type agent)
            ('interactive
             ;; Remove title watcher before unlinking to prevent
             ;; it from resetting the status back to running.
             (agents-workflow--remove-title-watcher agent)
             ;; Unlink buffer — don't kill it so the user can
             ;; continue interacting with the Claude session.
             (setf (agents-workflow-agent-buffer agent) nil))
            (_
             ;; Kill autonomous agents and their buffers.
             (agents-workflow--kill-agent agent)))
          (setf (agents-workflow-agent-status agent) 'idle))
      (wrong-type-argument
       (message "Warning: stale struct detected in %s, clearing registry entry"
                workflow-name)))

    ;; Remove hooks (only if no other workflows are running)
    (let ((any-running nil))
      (maphash (lambda (name other-wf)
                 (unless (equal name workflow-name)
                   (condition-case nil
                       (when (eq (agents-workflow-state other-wf) 'running)
                         (setq any-running t))
                     (error nil))))
               agents-workflow--registry)
      (unless any-running
        ;; Keep `claude-code-event-hook` registered — see load-time
        ;; registration at end of file.
        (advice-remove 'claude-code--do-send-command
                       #'agents-workflow--handle-send-command)
        (advice-remove 'claude-code--notify
                       #'agents-workflow--handle-bell)
        (advice-remove 'eat-term-send-string
                       #'agents-workflow--handle-eat-input)))

    ;; Clear from registry so it can be cleanly re-defined
    (condition-case nil
        (setf (agents-workflow-state wf) 'stopped)
      (error (remhash workflow-name agents-workflow--registry)))
    (message "Workflow %s stopped" workflow-name)))

(defun agents-workflow-pause (&optional workflow-name)
  "Pause workflow WORKFLOW-NAME.  Suppresses triggers without killing agents."
  (interactive
   (list (completing-read "Pause workflow: "
                          (hash-table-keys agents-workflow--registry) nil t)))
  (let ((wf (agents-workflow--get workflow-name)))
    (unless wf (error "No workflow named %s" workflow-name))
    (setf (agents-workflow-paused wf) t)
    ;; Pause polling timers
    (dolist (agent (agents-workflow-agents wf))
      (when-let ((timer (agents-workflow-agent-timer agent)))
        (cancel-timer timer)
        (setf (agents-workflow-agent-timer agent) nil)))
    (message "Workflow %s paused" workflow-name)))

(defun agents-workflow-resume (&optional workflow-name)
  "Resume workflow WORKFLOW-NAME.  Re-enables triggers and polling timers."
  (interactive
   (list (completing-read "Resume workflow: "
                          (hash-table-keys agents-workflow--registry) nil t)))
  (let ((wf (agents-workflow--get workflow-name)))
    (unless wf (error "No workflow named %s" workflow-name))
    (setf (agents-workflow-paused wf) nil)
    ;; Restart polling timers
    (dolist (agent (agents-workflow-agents wf))
      (when (and (eq (agents-workflow-agent-type agent) 'autonomous)
                 (agents-workflow-agent-interval agent))
        (agents-workflow--start-agent agent)))
    (message "Workflow %s resumed" workflow-name)))

;;;; Slack monitor

(defun agents-workflow--parse-slack-response (output)
  "Parse Slack monitor OUTPUT into a list of channel alists.
Returns nil if no channels or parse error."
  (condition-case nil
      (let* ((data (if (stringp output) (json-read-from-string output) output))
             (channels (alist-get 'channels data)))
        (when (and channels (> (length channels) 0))
          (append channels nil)))  ; convert vector to list
    (error nil)))

(defun agents-workflow--slack-review-prompt (workflow event)
  "Present Slack summaries from EVENT for user review in WORKFLOW.
Uses minibuffer with approve/edit/skip choices."
  (let* ((output (plist-get event :output))
         (channels (agents-workflow--parse-slack-response
                    (if (stringp output) output (json-encode output)))))
    (when channels
      (agents-workflow--slack-review-channels workflow channels))))

(defun agents-workflow--slack-review-channels (workflow channels)
  "Review each channel in CHANNELS list within WORKFLOW."
  (dolist (channel channels)
    (let* ((name (alist-get 'name channel))
           (summary (alist-get 'summary channel))
           (needs-reply (alist-get 'needs_reply channel))
           (draft (alist-get 'draft_reply channel))
           (prompt (format "[Slack] #%s\nSummary: %s%s\n\n[a]pprove  [e]dit  [s]kip: "
                           name summary
                           (if (and needs-reply draft)
                               (format "\nDraft reply: \"%s\"" draft)
                             ""))))
      (when needs-reply
        (let ((choice (read-char-choice prompt '(?a ?e ?s))))
          (pcase choice
            (?a (agents-workflow--slack-send-reply workflow channel draft))
            (?e (let ((edited (read-string "Edit reply: " draft)))
                  (agents-workflow--slack-send-reply workflow channel edited)))
            (?s (message "Skipped #%s" name))))))))

(defun agents-workflow--slack-send-reply (workflow channel reply)
  "Send REPLY to CHANNEL via an autonomous Claude agent in WORKFLOW.
Respects Slack safety rules by showing confirmation."
  (let* ((channel-id (alist-get 'id channel))
         (channel-name (alist-get 'name channel)))
    ;; Safety gate: confirm before sending
    (when (yes-or-no-p
           (format "Send to #%s (%s):\n\"%s\"\n\nConfirm? "
                   channel-name channel-id reply))
      ;; Find or create a transient autonomous agent for the send
      (let ((send-agent (make-agents-workflow-agent
                         :name (format "slack-send-%s" channel-id)
                         :type 'autonomous
                         :status 'idle
                         :directory (agents-workflow-directory workflow)
                         :system-prompt "Send the following message to the specified Slack channel using the Slack MCP tools. Send exactly the message provided, do not modify it."
                         :timeout 60)))
        (agents-workflow--run-autonomous
         send-agent
         (format "Send this message to Slack channel %s:\n\n%s" channel-id reply)
         workflow)
        (message "Sending reply to #%s..." channel-name)))))

;;;; Persistence (.eld file support)

(defcustom agents-workflow-projects-directory
  (expand-file-name "~/Documents/work/ai-work-toolkit/projects")
  "Directory containing workflow definition (.eld) files."
  :type 'directory
  :group 'agents-workflow)

(defun agents-workflow--generate-uuid ()
  "Generate a random UUID v4 string."
  (format "%08x-%04x-4%03x-%04x-%012x"
          (random (expt 16 8))
          (random (expt 16 4))
          (random (expt 16 3))
          (logior #x8000 (random #x3fff))
          (random (expt 16 12))))

(defun agents-workflow--workflow-directory (workflow-name)
  "Return the per-workflow subdirectory under the projects directory.
Each workflow lives in its own subdirectory under
`agents-workflow-projects-directory', co-located with notes/knowledge."
  (expand-file-name workflow-name agents-workflow-projects-directory))

(defun agents-workflow--state-file (workflow-name)
  "Return the state file path for WORKFLOW-NAME.
Stored inside the workflow's own subdirectory."
  (expand-file-name (concat "." workflow-name "-state.eld")
                    (agents-workflow--workflow-directory workflow-name)))

(defun agents-workflow-save-state (&optional workflow-name)
  "Save session state for WORKFLOW-NAME.
Persists session IDs and working directories for all agents,
including dynamically-added ones."
  (interactive
   (list (completing-read "Save state: "
                          (hash-table-keys agents-workflow--registry) nil t)))
  (let* ((wf (agents-workflow--get workflow-name))
         (file (agents-workflow--state-file workflow-name)))
    (unless wf (error "No workflow named %s" workflow-name))
    (let ((agent-states
           (mapcar (lambda (agent)
                     (let ((entry (list :name (agents-workflow-agent-name agent)
                                        :directory (agents-workflow-agent-directory agent))))
                       ;; Try to extract session-id from live process if not already set
                       (let ((sid (unless
                                      (and (eq (agents-workflow-agent-backend agent)
                                               'codex)
                                           (plist-get
                                            (agents-workflow-agent-metadata agent)
                                            :codex-fork-source))
                                    (or (agents-workflow-agent-session-id agent)
                                      (when-let* (((not (eq
                                                       (agents-workflow-agent-backend agent)
                                                       'codex)))
                                                  (buf (agents-workflow-agent-buffer agent)))
                                        (agents-workflow--extract-session-id-from-process buf))
                                      ;; Codex must keep an unknown identity
                                      ;; unknown.  Directory discovery remains
                                      ;; specific to the other backends.
                                      (pcase (agents-workflow-agent-backend agent)
                                        ('opencode (opencode-cli--latest-session-id-for-dir
                                                    (agents-workflow-agent-directory agent)))
                                        ('omp (omp-cli--latest-session-id-for-dir
                                              (agents-workflow-agent-directory agent))))))))
                         (when sid
                           (setf (agents-workflow-agent-session-id agent) sid)
                           (setq entry (plist-put entry :session-id sid))))
                       (let ((backend (agents-workflow-agent-backend agent)))
                         (when (and backend (not (eq backend 'claude)))
                           (setq entry (plist-put entry :backend backend))))
                       (when-let ((wtp (agents-workflow-agent-worktree-path agent)))
                         (setq entry (plist-put entry :worktree-path wtp)))
                       (when-let ((eds (agents-workflow-agent-extra-directories agent)))
                         (setq entry (plist-put entry :extra-directories eds)))
                       ;; Persist :metadata (e.g. :config-home / :section) so a
                       ;; personal agent restored from state alone keeps its
                       ;; account routing and Personal-section placement.
                       (when-let ((md (agents-workflow-agent-metadata agent)))
                         (setq entry (plist-put entry :metadata md)))
                       entry))
                   (agents-workflow-agents wf))))
      (when agent-states
        (let ((dir (file-name-directory file)))
          (unless (file-directory-p dir) (make-directory dir t)))
        (with-temp-file file
          (insert ";; -*- mode: lisp-data; -*-\n")
          (insert (format ";; Session state for workflow: %s\n" workflow-name))
          (pp (list :workflow workflow-name :agents agent-states)
              (current-buffer)))
        (message "Saved session state for %s" workflow-name)
        file))))

(defun agents-workflow-load-state (&optional workflow-name)
  "Load session state for WORKFLOW-NAME.
Restores session IDs and working directories to existing agents.
Agents present in the state file but not in the workflow definition
\(i.e. dynamically added in a previous session) are re-created."
  (interactive
   (list (completing-read "Load state: "
                          (hash-table-keys agents-workflow--registry) nil t)))
  (let* ((wf (agents-workflow--get workflow-name))
         (file (agents-workflow--state-file workflow-name)))
    (unless wf (error "No workflow named %s" workflow-name))
    (when (file-exists-p file)
      (let* ((data (with-temp-buffer
                     (insert-file-contents file)
                     (read (current-buffer))))
             (agent-states (plist-get data :agents))
             (restored 0)
             (created 0))
        (dolist (state agent-states)
          (let ((name (plist-get state :name))
                (session-id (plist-get state :session-id))
                (directory (plist-get state :directory))
                (backend (plist-get state :backend))
                (worktree-path (plist-get state :worktree-path))
                (extra-dirs (plist-get state :extra-directories))
                (metadata (plist-get state :metadata)))
            (if-let ((agent (agents-workflow--find-agent-by-name wf name)))
                ;; Existing agent — restore session ID, directory, and worktree
                (progn
                  (when session-id
                    (setf (agents-workflow-agent-session-id agent) session-id))
                  (when directory
                    (setf (agents-workflow-agent-directory agent) directory))
                  (when worktree-path
                    (setf (agents-workflow-agent-worktree-path agent) worktree-path))
                  (when extra-dirs
                    (setf (agents-workflow-agent-extra-directories agent) extra-dirs))
                  ;; Restore :metadata (account routing / Personal section) when
                  ;; the state carries it; never clobber existing metadata with nil.
                  (when metadata
                    (setf (agents-workflow-agent-metadata agent) metadata))
                  (cl-incf restored))
              ;; Agent from a previous session — re-create it
              (let ((agent (make-agents-workflow-agent
                            :name name
                            :type 'interactive
                            :backend (or backend 'claude)
                            :status 'idle
                            :directory (or directory (agents-workflow-directory wf))
                            :session-id session-id
                            :worktree-path worktree-path
                            :extra-directories extra-dirs
                            :metadata metadata)))
                (setf (agents-workflow-agents wf)
                      (append (agents-workflow-agents wf) (list agent)))
                (cl-incf created)))))
        (message "Restored %d agents, re-created %d for %s"
                 restored created workflow-name)
        (+ restored created)))))

(defun agents-workflow-clear-state (&optional workflow-name)
  "Delete saved session state for WORKFLOW-NAME."
  (interactive
   (list (completing-read "Clear state: "
                          (hash-table-keys agents-workflow--registry) nil t)))
  (let ((file (agents-workflow--state-file workflow-name)))
    (when (file-exists-p file)
      (delete-file file)
      (message "Cleared session state for %s" workflow-name))))

(defun agents-workflow--save-all-states ()
  "Save session state for all registered workflows.
Called automatically on Emacs exit via `kill-emacs-hook'."
  (maphash (lambda (name _wf)
             (condition-case err
                 (progn
                   (agents-workflow-save-state name)
                   (agents-workflow-save name))
               (error (message "Warning: could not save %s: %s"
                               name (error-message-string err)))))
           agents-workflow--registry))

(add-hook 'kill-emacs-hook #'agents-workflow--save-all-states)

(defun agents-workflow--serialize-agent (agent &optional workflow)
  "Serialize AGENT struct back to a plist suitable for saving.
When WORKFLOW is provided, the agent's directory is only included
if it differs from the workflow directory."
  (let ((plist (list :name (agents-workflow-agent-name agent)
                     :type (agents-workflow-agent-type agent))))
    ;; Save backend only when non-default
    (let ((backend (agents-workflow-agent-backend agent)))
      (when (and backend (not (eq backend 'claude)))
        (setq plist (plist-put plist :backend backend))))
    ;; Save per-agent directory when it differs from the workflow's
    (let ((agent-dir (agents-workflow-agent-directory agent)))
      (when (and agent-dir
                 (not (and workflow
                           (equal (file-truename agent-dir)
                                  (file-truename (agents-workflow-directory workflow))))))
        (setq plist (plist-put plist :directory agent-dir))))
    (if-let ((spf (agents-workflow-agent-system-prompt-file agent)))
        ;; Prefer file reference over inline string
        (setq plist (plist-put plist :system-prompt-file spf))
      (when-let ((sp (agents-workflow-agent-system-prompt agent)))
        (setq plist (plist-put plist :system-prompt sp))))
    (when-let ((pt (agents-workflow-agent-prompt-template agent)))
      (setq plist (plist-put plist :prompt-template pt)))
    (when-let ((iv (agents-workflow-agent-interval agent)))
      (setq plist (plist-put plist :interval iv)))
    (when (/= (agents-workflow-agent-timeout agent) 120)
      (setq plist (plist-put plist :timeout (agents-workflow-agent-timeout agent))))
    (when-let ((md (agents-workflow-agent-metadata agent)))
      (setq plist (plist-put plist :metadata md)))
    (when-let ((wtp (agents-workflow-agent-worktree-path agent)))
      (setq plist (plist-put plist :worktree-path wtp)))
    (when-let ((eds (agents-workflow-agent-extra-directories agent)))
      (setq plist (plist-put plist :extra-directories eds)))
    plist))

(defun agents-workflow--serialize-trigger (trigger)
  "Serialize TRIGGER plist, warning if :when contains a lambda."
  (let ((result (list :on (plist-get trigger :on))))
    (when-let ((from (plist-get trigger :from)))
      (setq result (plist-put result :from from)))
    (when-let ((match (plist-get trigger :match)))
      (setq result (plist-put result :match match)))
    (when-let ((when-fn (plist-get trigger :when)))
      (if (symbolp when-fn)
          (setq result (plist-put result :when when-fn))
        (message "Warning: :when lambda in trigger cannot be saved, skipping")
        nil))
    (let ((do-fn (plist-get trigger :do)))
      (if (symbolp do-fn)
          (setq result (plist-put result :do do-fn))
        (message "Warning: :do lambda in trigger cannot be saved, skipping")
        (setq result nil)))
    result))

(defun agents-workflow--serialize (workflow)
  "Serialize WORKFLOW to a plist for saving to .eld file.
Validates the struct layout before serializing to catch stale
in-memory structs created before a field was added."
  ;; Guard: agents slot must be a list of agent structs, not a symbol.
  ;; A mismatch indicates the in-memory struct uses an outdated layout.
  (let ((agents-val (agents-workflow-agents workflow)))
    (when (and agents-val (not (listp agents-val)))
      (error "Workflow %s has stale struct layout (agents slot is %S, not a list). \
Stop the workflow, re-evaluate agents-workflow.el, and restart it"
             (agents-workflow-name workflow) (type-of agents-val))))
  (let ((triggers (cl-remove nil
                             (mapcar #'agents-workflow--serialize-trigger
                                     (agents-workflow-triggers workflow))))
        (result (list :name (agents-workflow-name workflow)
                      :directory (agents-workflow-directory workflow))))
    (when-let ((cf (agents-workflow-context-file workflow)))
      (setq result (plist-put result :context-file cf)))
    (setq result (plist-put result :agents
                            (mapcar (lambda (a)
                                      (agents-workflow--serialize-agent a workflow))
                                    (agents-workflow-agents workflow))))
    (setq result (plist-put result :triggers triggers))
    (when-let ((panels (agents-workflow-panels workflow)))
      (setq result (plist-put result :panels panels)))
    result))

(defun agents-workflow-save (&optional workflow-name file)
  "Save WORKFLOW-NAME definition to FILE as .eld.
If FILE is nil, save to `agents-workflow-projects-directory'/NAME.eld."
  (interactive
   (list (completing-read "Save workflow: "
                          (hash-table-keys agents-workflow--registry) nil t)))
  (let* ((wf (agents-workflow--get workflow-name))
         (file (or file
                   (expand-file-name
                    (concat workflow-name ".eld")
                    (agents-workflow--workflow-directory workflow-name))))
         (data (agents-workflow--serialize wf))
         (dir (file-name-directory file)))
    (unless wf (error "No workflow named %s" workflow-name))
    (unless (file-directory-p dir) (make-directory dir t))
    (with-temp-file file
      (insert ";; -*- mode: lisp-data; -*-\n")
      (insert (format ";; Claude Workflow: %s\n" workflow-name))
      (pp data (current-buffer)))
    (message "Saved workflow %s to %s" workflow-name file)
    file))

(defun agents-workflow-load-file (file)
  "Load a workflow definition from .eld FILE and register it."
  (interactive
   (list (read-file-name "Load workflow: "
                         agents-workflow-projects-directory nil t nil
                         (lambda (f) (string-suffix-p ".eld" f)))))
  (let* ((data (with-temp-buffer
                 (insert-file-contents file)
                 (read (current-buffer))))
         (name (plist-get data :name))
         (directory (plist-get data :directory))
         (context-file (plist-get data :context-file))
         (agents (plist-get data :agents))
         (triggers (plist-get data :triggers))
         (panels (plist-get data :panels)))
    (unless name (error "Workflow file %s missing :name" file))
    (agents-workflow-define name
      :directory (or directory (file-name-directory file))
      :context-file context-file
      :agents agents
      :triggers triggers
      :panels panels)
    ;; Also restore saved session-ids so dashboard relaunches can --resume
    (when (file-exists-p (agents-workflow--state-file name))
      (condition-case err
          (agents-workflow-load-state name)
        (error (message "Warning: could not load state for %s: %s"
                        name (error-message-string err)))))
    (message "Loaded workflow %s from %s" name file)
    name))

(defun agents-workflow-load-directory (&optional directory)
  "Load all .eld workflow files from DIRECTORY.
Defaults to `agents-workflow-projects-directory'.

Workflows are organized as
`<projects-directory>/<workflow-name>/<workflow-name>.eld'.
This function loads `.eld' files one level deep into immediate
subdirectories. Top-level `.eld' files are also loaded for backward
compatibility, but new workflows should live inside their own
subdirectory so that workflow notes/knowledge can be co-located."
  (interactive)
  (let* ((dir (or directory agents-workflow-projects-directory))
         (top-level
          (cl-remove-if
           (lambda (f) (string-match-p "-state\\.eld\\'" f))
           (directory-files dir t "\\.eld\\'")))
         (subdir-eld
          (cl-loop for entry in (directory-files dir t directory-files-no-dot-files-regexp)
                   when (file-directory-p entry)
                   append (cl-remove-if
                           (lambda (f) (string-match-p "-state\\.eld\\'" f))
                           (directory-files entry t "\\.eld\\'"))))
         (files (append top-level subdir-eld))
         (loaded nil))
    (dolist (file files)
      (condition-case err
          (push (agents-workflow-load-file file) loaded)
        (error (message "Error loading %s: %s" file (error-message-string err)))))
    (message "Loaded %d workflows from %s" (length loaded) dir)
    (nreverse loaded)))

;;;; Built-in trigger actions

(defun agents-workflow-trigger-pm (workflow event)
  "Trigger the PM agent with context from EVENT in WORKFLOW.
For interactive agents, sends the context as a message to the terminal.
For autonomous agents, enqueues it as a background task."
  (let* ((pm-agent (agents-workflow--find-agent-by-name workflow "pm"))
         (context (or (plist-get event :output) "Task completed")))
    (when pm-agent
      (pcase (agents-workflow-agent-type pm-agent)
        ('interactive
         (if-let ((buf (agents-workflow-agent-buffer pm-agent)))
             (when (buffer-live-p buf)
               (let ((prompt (agents-workflow--build-prompt pm-agent context)))
                 (agents-workflow--send-to-interactive pm-agent buf prompt)
                 (message "Sent task summary to PM agent")))
           (message "PM agent has no linked session — link it first")))
        ('autonomous
         (agents-workflow--enqueue-autonomous pm-agent context))))))

(defun agents-workflow-slack-review (workflow event)
  "Review Slack messages from EVENT in WORKFLOW."
  (agents-workflow--slack-review-prompt workflow event))

(defun agents-workflow-trigger-agent (workflow event agent-name &optional context)
  "Generic trigger: run AGENT-NAME in WORKFLOW with CONTEXT from EVENT."
  (when-let ((agent (agents-workflow--find-agent-by-name workflow agent-name)))
    (agents-workflow--enqueue-autonomous
     agent (or context (plist-get event :output) ""))))

;;;; Auto-load workflow definitions on startup

(defun agents-workflow--auto-load ()
  "Load all workflow definitions from `agents-workflow-projects-directory'."
  (when (file-directory-p agents-workflow-projects-directory)
    (agents-workflow-load-directory agents-workflow-projects-directory)))

(unless (or noninteractive (featurep 'agents-workflow))
  (if after-init-time
      (agents-workflow--auto-load)
    (add-hook 'after-init-hook #'agents-workflow--auto-load)))

;; Register event handler at load time. It's a pure function that no-ops
;; when it can't find a matching agent, so leaving it installed when no
;; workflow is running is safe. Registering only at workflow-start caused
;; stop-hook payloads (Last Output) to be dropped between runs.
(with-eval-after-load 'claude-code
  (add-hook 'claude-code-event-hook #'agents-workflow--handle-claude-event))

(provide 'agents-workflow)
;;; agents-workflow.el ends here
