;;; daemons-systemd.el --- UI for managing init system daemons (services) -*- lexical-binding: t -*-

;; Copyright (c) 2018 Chris Bowdon
;;
;; Author: Chris Bowdon
;; URL: https://github.com/cbowdon/daemons.el
;;
;; This file is not part of GNU Emacs.
;;
;;; License: GPLv3
;;
;; Created: February 13, 2018
;; Modified: December 15, 2018
;; Version: 2.1.0
;; Keywords: unix convenience
;; Package-Requires: ((emacs "25.1"))
;;
;;; Commentary:
;; This file provides systemd support for daemons.el.

;;; Code:
(require 'seq)
(require 'daemons)
;; string-suffix-p and friends at run time, not autoloaded before Emacs 28.
(require 'subr-x)

(defcustom daemons-systemd-is-user nil
  "Determines if we want to run commands as `--user'"
  :type 'boolean
  :group 'daemons)

(defcustom daemons-systemctl-command-fn #'daemons-systemctl-cmd
  "Function used to return string systemctl commands suitable for `shell-command'.

It should take two string input arguments, denoting the desired systemctl
command, and the service to run the command with.  The command may be
several words, such as \"show -p LoadState,ActiveState\".

The default value for this user option will respect the value of
`daemons-systemd-is-user'.  In order to also do this for any custom value of
this option, see the implementation of `daemons-systemd--cmd'."
  :type 'function
  :group 'daemons)

(defcustom daemons-systemd-color nil
  "If non-nil, colorize services in systemd buffers according to their statuses.
The status command then runs with SYSTEMD_COLORS=1 SYSTEMD_URLIFY=0, set
by `env' right before systemctl, so that journal lines of priority err
and above can be marked; see `daemons-systemd--status-cmd'.  With a
custom `daemons-systemctl-command-fn' that wraps sudo, sudo then runs
env: if sudoers allows only systemctl, leave this off.  Wrappers that
pass no environment on, such as ssh or sh -c, keep the plain colours of
the state but lose the marks on journal lines."
  :type 'boolean
  :group 'daemons)

(defface daemons-systemd-enabled
  '((((class color)) (:foreground "green")))
  "Face used in systemd buffers for enabled services.")

(defface daemons-systemd-disabled
  '((((class color)) (:foreground "DimGrey")))
  "Face used in systemd buffers for disabled services.")

(defface daemons-systemd-alias
  '((((class color)) (:foreground "cyan")))
  "Face used in systemd buffers for alias services.")

(defface daemons-systemd-linked
  '((((class color)) (:foreground "cyan")))
  "Face used in systemd buffers for linked services.")

(defface daemons-systemd-masked
  '((((class color)) (:foreground "LightCoral")))
  "Face used in systemd buffers for masked services.")

(defface daemons-systemd-static
  '((((class color)) (:foreground "DimGrey" :italic t)))
  "Face used in systemd buffers for static services.")

(defface daemons-systemd-generated
  '((((class color)) (:foreground "silver")))
  "Face used in systemd buffers for generated services.")

(defface daemons-systemd-indirect
  '((((class color)) (:foreground "DimGrey")))
  "Face used in systemd buffers for indirect services.")

(defface daemons-systemd-transient
  '((((class color)) (:foreground "DimGrey")))
  "Face used in systemd buffers for transient services.")

(defface daemons-systemd-bad
  '((((class color)) (:foreground "red" :bold t)))
  "Face used in systemd buffers for bad services.")

(defface daemons-systemd-changing
  '((((class color)) (:foreground "yellow")))
  "Face used in systemd status output for units that are changing state."
  :group 'daemons)

(defface daemons-systemd-label
  '((t (:inherit bold)))
  "Face used in systemd status output for the Loaded: and Active: labels."
  :group 'daemons)

(defun daemons-systemd--color (status string)
  "Colorize STRING according to STATUS."
  (cond ((null daemons-systemd-color) string)
        ((or (string= status "enabled") (string= status "enabled-runtime"))
         (propertize string 'font-lock-face 'daemons-systemd-enabled))
        ((string= status "disabled") (propertize string 'font-lock-face 'daemons-systemd-disabled))
        ((string= status "alias") (propertize string 'font-lock-face 'daemons-systemd-alias))
        ((or (string= status "linked") (string= status "linked-runtime"))
         (propertize string 'font-lock-face 'daemons-systemd-alias))
        ((or (string= status "masked") (string= status "masked-runtime"))
         (propertize string 'font-lock-face 'daemons-systemd-masked))
        ((string= status "static") (propertize string 'font-lock-face 'daemons-systemd-static))
        ((string= status "generated") (propertize string 'font-lock-face 'daemons-systemd-generated))
        ((string= status "indirect") (propertize string 'font-lock-face 'daemons-systemd-indirect))
        ((string= status "transient") (propertize string 'font-lock-face 'daemons-systemd-transient))
        ((string= status "bad") (propertize string 'font-lock-face 'daemons-systemd-bad))
        (t string)))

(defun daemons-systemd--cmd ()
  "Appends `--user' to the `systemctl' call if `daemons-systemd-is-user' is set"
  (if daemons-systemd-is-user
      "systemctl --user"
    "systemctl"))

(defun daemons--systemd-documentation-for (service)
  "Return documentation for SERVICE."
  (let* ((output (shell-command-to-string
                  (format "systemctl show %s --no-pager" service)))
         (lines (split-string output "\n"))
         (prefix "Description=")
         (desc (seq-find (lambda (s) (string-prefix-p prefix s)) lines)))
    (when desc
      (substring desc (length prefix)))))

(defun daemons--systemd-eldoc-function (callback &rest _ignored)
  "Document service at point by calling CALLBACK."
  (when-let* ((maybe-service (thing-at-point 'symbol))
              (line (thing-at-point 'line))
              ((string= maybe-service (car (split-string (string-trim line)))))
              (result (daemons--systemd-documentation-for maybe-service)))
    (funcall callback result
             :thing maybe-service
             :face 'font-lock-variable-name-face)))

(defun daemons-systemctl-cmd (command service)
  "Return a string suitable for `shell-command' for COMMAND run with SERVICE.

COMMAND should be a valid systemctl command, and SERVICE an existing systemd
service.  Both should be strings.

\"--user\" will be appended to the systemctl call if `daemons-systemd-is-user' is set."
  (format "%s %s %s" (daemons-systemd--cmd) command service))

(defconst daemons-systemd--colour-vars "SYSTEMD_COLORS=1 SYSTEMD_URLIFY=0"
  "Environment that makes systemctl colour its output.")

(defconst daemons-systemd--systemctl-command-regexp
  (let ((word "[^ \t;&|()]+"))
    (concat
     ;; The start of a command: of the string, or after ; & | or (.
     "\\(?:\\`\\|[;&|(]\\)[ \t]*"
     ;; Optional variable assignments, such as LC_ALL=C.
     "\\(?:[A-Za-z_][A-Za-z0-9_]*=" "[^ \t;&|()]*" "[ \t]+\\)*"
     ;; An optional sudo or doas with its options and their arguments.
     "\\(?:\\(?:" word "/\\)?\\(?:sudo\\|doas\\)"
     "\\(?:[ \t]+" word "\\)*?[ \t]+\\)?"
     ;; systemctl itself, possibly with a directory, as a whole word.
     "\\(\\(?:" word "/\\)?systemctl\\)\\(?:[ \t]\\|\\'\\)"))
  "Regexp for a systemctl that runs as a command; group 1 is the systemctl.")

(defun daemons-systemd--status-cmd (service)
  "Return the shell command that shows the status of SERVICE.
With `daemons-systemd-color', systemctl is asked for colours so that
`daemons-systemd--mark-journal-errors' can find journal lines of priority
err and above.  The variables are set by `env' right before the first
systemctl that runs as a command, so they survive a wrapper such as sudo,
which drops the caller's environment.  A systemctl elsewhere, such as an
argument of `test -x', is left alone.  A command without such a systemctl
gets them exported first, which keeps shell builtins and compound
commands working."
  (let ((cmd (funcall daemons-systemctl-command-fn "status" service))
        (case-fold-search nil))
    (cond ((not daemons-systemd-color) cmd)
          ((string-match daemons-systemd--systemctl-command-regexp cmd)
           (concat (substring cmd 0 (match-beginning 1))
                   "env " daemons-systemd--colour-vars " "
                   (substring cmd (match-beginning 1))))
          (t (concat "export " daemons-systemd--colour-vars "; " cmd)))))

(defconst daemons-systemd--status-font-lock-keywords
  '(("^ *\\(Loaded\\|Active\\):" 1 'daemons-systemd-label)
    ("^ *Active: \\(active\\(?: ([^)\n]*)\\)?\\)" 1 'daemons-systemd-enabled)
    ("^ *Active: \\(failed\\(?: ([^)\n]*)\\)?\\|inactive (dead)\\)" 1 'daemons-systemd-bad)
    ("^ *Active: \\(maintenance\\(?: ([^)\n]*)\\)?\\)" 1 'daemons-systemd-bad)
    ("^ *Active: \\(\\(?:\\(?:de\\)?activating\\|reloading\\|refreshing\\)\\(?: ([^)\n]*)\\)?\\)"
     1 'daemons-systemd-changing))
  "Font-lock keywords for systemctl status output.")

(defconst daemons-systemd--escape-regexp
  "\e\\[[0-9;:]*m\\|\e]8;;[^\a\e\n]*\\(?:\a\\|\e\\\\\\)"
  "Regexp for the SGR and hyperlink escapes in coloured systemctl output.")

(defun daemons-systemd--mark-journal-errors ()
  "Give journal lines of priority err and above `daemons-systemd-bad'.
systemd starts the message of such a line with bold red; the journal
follows the first empty line after the Active: line.  A bold line with a
red unit name inside, as systemd logs notices, is not one of them."
  (save-excursion
    (goto-char (point-min))
    (when (and (re-search-forward "^ *Active:" nil t)
               (re-search-forward "^$" nil t))
      (while (re-search-forward "^[^\e\n]*: \\(\e\\[0;1;31m\\)" nil t)
        (put-text-property (match-beginning 1) (line-end-position)
                           'font-lock-face 'daemons-systemd-bad)))))

(defun daemons-systemd--strip-escapes ()
  "Delete the escapes coloured systemctl output contains."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward daemons-systemd--escape-regexp nil t)
      (replace-match ""))))

(defun daemons-systemd--setup-output ()
  "Colour systemd output in the current `daemons-output-mode' buffer.
Does nothing unless `daemons-systemd-color' is set."
  (when (and daemons-systemd-color
             ;; Not to break the mode if the init system cannot be found.
             (eq (ignore-errors (daemons-init-system-submodule)) 'daemons-systemd))
    (let ((inhibit-read-only t))
      (daemons-systemd--mark-journal-errors)
      (daemons-systemd--strip-escapes))
    (setq-local font-lock-defaults
                '(daemons-systemd--status-font-lock-keywords t))))

(add-hook 'daemons-output-mode-hook #'daemons-systemd--setup-output)

(defconst daemons-systemd--status-line-properties
  "LoadState,ActiveState,SubState,UnitFileState,ActiveEnterTimestamp"
  "Unit properties `daemons-systemd--status-line' asks systemctl for.")

(defun daemons-systemd--show-properties (output)
  "Return an alist of the Key=Value lines in `systemctl show' OUTPUT.
Other lines, such as warnings on stderr, are skipped."
  (let (properties)
    (dolist (line (split-string output "\n") (nreverse properties))
      (when (string-match "\\`\\([A-Za-z]+\\)=\\(.*\\)\\'" line)
        (push (cons (match-string 1 line) (match-string 2 line)) properties)))))

(defconst daemons-systemd--unit-type-regexp
  (concat "\\.\\(?:service\\|socket\\|device\\|mount\\|automount\\|swap"
          "\\|target\\|path\\|timer\\|slice\\|scope\\)\\'")
  "Regexp for the unit type suffix of a systemd unit name.")

(defun daemons-systemd--unit-name (name)
  "Return NAME with \".service\" appended unless it has a unit type."
  (if (string-match-p daemons-systemd--unit-type-regexp name)
      name
    (concat name ".service")))

(defun daemons-systemd--status-line-face (active-state)
  "Return the face for a unit in ACTIVE-STATE, or nil.
The same as in the status buffer, see
`daemons-systemd--status-font-lock-keywords'."
  (pcase active-state
    ("active" 'daemons-systemd-enabled)
    ((or "failed" "inactive" "maintenance") 'daemons-systemd-bad)
    ((or "activating" "deactivating" "reloading" "refreshing") 'daemons-systemd-changing)))

(defun daemons-systemd--status-line-colour (face string)
  "Return STRING in FACE if `daemons-systemd-color' is set."
  (if (and daemons-systemd-color face)
      (propertize string 'face face)
    string))

(defun daemons-systemd--remote-host-p ()
  "Return non-nil if `default-directory' is on another host.
A local /sudo:: directory, as from `daemons-always-sudo', is not."
  (let ((host (file-remote-p default-directory 'host)))
    (and host (not (member host (list (system-name) "localhost" ""))))))

(defun daemons-systemd--status-line-time (timestamp)
  "Return the time of day in TIMESTAMP, with the date unless it is today.
On a remote host, whose date may differ from ours, the date is always shown.
Return nil if TIMESTAMP has no date, as with \"n/a\"."
  (when (string-match (concat "\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\) "
                              "\\([0-9]\\{1,2\\}:[0-9]\\{2\\}\\)")
                      timestamp)
    (let ((date (match-string 1 timestamp))
          (time (match-string 2 timestamp)))
      (if (and (not (daemons-systemd--remote-host-p))
               (string= date (format-time-string "%F")))
          time
        (concat date " " time)))))

(defun daemons-systemd--status-line (name)
  "Return a one-line status of the systemd unit NAME.
For example \"rygel.service: active (running) since 09:14 \u2014 enabled\".
The fields come from one `systemctl show' call, so they agree with each
other.  The state is coloured if `daemons-systemd-color' is set."
  (let* ((unit (daemons-systemd--unit-name name))
         (output (daemons--shell-command-to-string
                  (funcall daemons-systemctl-command-fn
                           (format "show -p %s"
                                   daemons-systemd--status-line-properties)
                           unit)))
         (properties (daemons-systemd--show-properties output))
         (property (lambda (key) (or (cdr (assoc key properties)) ""))))
    (unless (and (assoc "LoadState" properties) (assoc "ActiveState" properties))
      (error "Unexpected output from systemctl show %s: %s" unit output))
    (let ((load (funcall property "LoadState"))
          (active (funcall property "ActiveState"))
          (sub (funcall property "SubState"))
          (file (funcall property "UnitFileState"))
          (since (funcall property "ActiveEnterTimestamp")))
      (concat
       unit ": "
       (if (and (string= load "not-found") (string= active "inactive"))
           (daemons-systemd--status-line-colour 'daemons-systemd-bad "no such unit")
         (let ((time (and (string= active "active")
                          (daemons-systemd--status-line-time since))))
           (concat
            ;; A unit file that failed to load, or is masked, would
            ;; otherwise read like a cleanly stopped unit.
            (unless (or (member load '("loaded" "")) (equal load file))
              (concat (daemons-systemd--status-line-colour 'daemons-systemd-bad load) ", "))
            (daemons-systemd--status-line-colour
             (daemons-systemd--status-line-face active)
             (format "%s (%s)" active sub))
            (when time (concat " since " time))
            (unless (string= file "") (concat " \u2014 " file)))))))))

(daemons-define-submodule daemons-systemd
  "Daemons submodule for systemd."

  :test (and (eq system-type 'gnu/linux)
             (executable-find "systemctl"))
  :commands
  '((status . daemons-systemd--status-cmd)
    (start . (lambda (name) (funcall daemons-systemctl-command-fn "start" name)))
    (stop . (lambda (name) (funcall daemons-systemctl-command-fn "stop" name)))
    (restart . (lambda (name) (funcall daemons-systemctl-command-fn "restart" name)))
    (reload . (lambda (name) (funcall daemons-systemctl-command-fn "reload" name)))
    (enable . (lambda (name) (funcall daemons-systemctl-command-fn "enable" name)))
    (disable . (lambda (name) (funcall daemons-systemctl-command-fn "disable" name)))
    (status-line . daemons-systemd--status-line))

  :list (daemons-systemd--list)

  :headers [("Daemon (service)" 60 t) ("Enabled" 20 t) ("Active" 15 t)]

  :eldoc-documentation-function #'daemons--systemd-eldoc-function)

(defun daemons-systemd--parse-list-item (raw-systemctl-output)
  "Parse a single line from RAW-SYSTEMCTL-OUTPUT into a tabulated list item."
  (let* ((parts (split-string raw-systemctl-output))
         (name (replace-regexp-in-string "\.service" "" (car parts)))
         (status (cadr parts)))
    (list name (vector (daemons-systemd--color status name) (daemons-systemd--color status status)))))

(defun daemons-systemd--item-is-simple-service-p (item)
  "Return non-nil if ITEM is not a template service.
ITEM should correspond to the output type of `daemons-systemd--parse-list-item'."
  (not (string-match-p "@$" (car item))))

(defun daemons-systemd--active-state (active sub)
  "Return the short state of a unit whose ACTIVE and SUB states are given.
This is SUB, such as \"running\" or \"dead\", except while the unit
changes state: then SUB is a step such as \"start-pre\", and ACTIVE,
such as \"activating\", says more."
  (if (member active '("activating" "deactivating" "reloading"))
      active
    sub))

(defun daemons-systemd--active-color (state)
  "Return STATE, colorized if `daemons-systemd-color' is set.
A dead unit is dimmed, not marked bad: for a timer-driven oneshot unit
that is the normal state between runs."
  (let ((face (pcase state
                ((or "running" "exited") 'daemons-systemd-enabled)
                ("failed" 'daemons-systemd-bad)
                ((or "activating" "deactivating" "reloading") 'daemons-systemd-changing)
                ((or "dead" "inactive") 'daemons-systemd-disabled))))
    (if (and daemons-systemd-color face)
        (propertize state 'font-lock-face face)
      state)))

(defun daemons-systemd--list-output (command)
  "Return the lines of the systemctl COMMAND for the list, without escapes.
systemctl colours its output when SYSTEMD_COLORS is set in the
environment, here or on a remote host, which would break the parsing."
  (daemons--split-lines
   (replace-regexp-in-string
    daemons-systemd--escape-regexp ""
    (daemons--shell-command-to-string
     (format "%s %s" (daemons-systemd--cmd) command)))))

(defun daemons-systemd--active-states ()
  "Return a hash table of the short active state of each loaded service.
The keys are unit names such as \"foo.service\".  Return nil if
`systemctl list-units' printed only lines that are not units, such as
\"Failed to connect to bus\": then the states are unknown."
  (let ((states (make-hash-table :test 'equal))
        (other-output nil))
    (dolist (line (daemons-systemd--list-output
                   "list-units --type=service --all --no-legend"))
      (let ((parts (split-string line)))
        ;; Failed and not-found units are marked with a bullet.
        (when (member (car parts) '("\u25cf" "*"))
          (setq parts (cdr parts)))
        (pcase-let ((`(,unit ,_load ,active ,sub . ,_) parts))
          (if (and sub (string-suffix-p ".service" unit))
              (puthash unit (daemons-systemd--active-state active sub) states)
            (when parts (setq other-output t))))))
    (unless (and other-output (zerop (hash-table-count states)))
      states)))

(defun daemons-systemd--alias-targets (aliases)
  "Return a hash table of the unit each of ALIASES is an alias of.
ALIASES are unit names such as \"dbus-org.bluez.service\"; templates
must not be among them, as `systemctl show' rejects those.  One
`systemctl show -p Id' call resolves all of them.  It prints the Ids in
order and stops at a name it rejects, so the aliases before that one are
still resolved.  systemd before 246 lists no unit file as an alias, so
there this is not called."
  (let ((ids nil))
    (dolist (line (daemons--split-lines
                   (daemons--shell-command-to-string
                    (format "%s show -p Id %s" (daemons-systemd--cmd)
                            (mapconcat #'shell-quote-argument aliases " ")))))
      (when (string-match "\\`Id=\\(.+\\)\\'" line)
        (push (match-string 1 line) ids)))
    (let ((targets (make-hash-table :test 'equal)))
      ;; Stops at the shorter list: aliases without an Id stay unresolved.
      (seq-mapn (lambda (alias id) (puthash alias id targets))
                aliases (nreverse ids))
      targets)))

(defun daemons-systemd--list ()
  "Return a list of daemons on a systemd system.
Each item is (NAME [NAME ENABLED ACTIVE]).  Units that `systemctl
list-units' does not report have never been loaded; they are inactive.
An alias, which `systemctl list-units' reports under its unit's name,
shows the state of that unit (see `daemons-systemd--alias-targets').
If `systemctl list-units' fails, ACTIVE is \"unknown\"."
  (let* ((states (daemons-systemd--active-states))
         (lines (daemons-systemd--list-output
                 "list-unit-files --type=service --no-legend"))
         (aliases (and states
                       (seq-filter
                        (lambda (unit)
                          (not (or (gethash unit states)
                                   (string-match-p "@\\." unit))))
                        (delq nil (mapcar
                                   (lambda (line)
                                     (let ((parts (split-string line)))
                                       (and (equal (cadr parts) "alias") (car parts))))
                                   lines)))))
         (targets (and aliases (daemons-systemd--alias-targets aliases))))
    (thread-last lines
      (seq-map (lambda (line)
                 (let* ((item (daemons-systemd--parse-list-item line))
                        (unit (car (split-string line)))
                        (state (cond ((not states) "unknown")
                                     ((gethash unit states))
                                     ((and targets (gethash unit targets))
                                      (gethash (gethash unit targets) states "inactive"))
                                     (t "inactive"))))
                   (list (car item)
                         (vconcat (cadr item)
                                  (vector (daemons-systemd--active-color state)))))))
      (seq-filter 'daemons-systemd--item-is-simple-service-p))))

(defun daemons-systemd-toggle-user ()
  "Toggle showing of user services"
  (interactive)
  (setq daemons-systemd-is-user (not daemons-systemd-is-user))
  (revert-buffer))

(provide 'daemons-systemd)
;;; daemons-systemd.el ends here
