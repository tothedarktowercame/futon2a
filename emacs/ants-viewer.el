;;; ants-viewer.el --- Watch or replay a Futon ants v2 run -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Load this file, then use M-x ants-viewer-watch or M-x ants-viewer-replay.
;; The Clojure driver owns world evolution and replay validation.  This viewer
;; displays its JSON lines and retains display history only in the *ants* buffer.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defgroup ants-viewer nil
  "Display Futon ants v2 runs."
  :group 'applications)

(defcustom ants-viewer-futon2a-root "~/code/futon2a"
  "Directory containing the futon2a `:v2-view' Clojure alias."
  :type 'directory)

(defcustom ants-viewer-command '("clojure" "-Srepro" "-M:v2-view")
  "Viewer driver executable and arguments, before `live' or `replay'.
The default uses the standalone futon2a `:v2-view' alias."
  :type '(cons (string :tag "Executable") (repeat (string :tag "Argument"))))

(defcustom ants-viewer-play-interval 0.6
  "Seconds per frame during automatic playback."
  :type 'number)

(defvar-keymap ants-viewer-mode-map
  :doc "Keys for navigating the Ant Farm."
  "n" #'ants-viewer-next
  "p" #'ants-viewer-previous
  "a" #'ants-viewer-auto-play
  "q" #'ants-viewer-quit)

(cl-defstruct (ants-viewer--frame (:constructor ants-viewer--make-frame))
  display deliveries)

(defvar-local ants-viewer--process nil)
(defvar-local ants-viewer--stderr nil)
(defvar-local ants-viewer--pending "")
(defvar-local ants-viewer--start nil)
(defvar-local ants-viewer--frames nil)
(defvar-local ants-viewer--steps nil)
(defvar-local ants-viewer--index 0)
(defvar-local ants-viewer--live nil)
(defvar-local ants-viewer--follow nil)
(defvar-local ants-viewer--timer nil)
(defvar-local ants-viewer--terminal nil)

(define-derived-mode ants-viewer-mode special-mode "Ant Farm"
  "Major mode for watching the ants stream and navigating retained frames."
  (setq-local truncate-lines t)
  (buffer-disable-undo)
  (setq ants-viewer--steps (make-hash-table :test 'eql))
  (add-hook 'kill-buffer-hook #'ants-viewer--stop nil t)
  (add-hook 'change-major-mode-hook #'ants-viewer--stop nil t))

(defun ants-viewer--cancel-timer ()
  (when (timerp ants-viewer--timer)
    (cancel-timer ants-viewer--timer))
  (setq ants-viewer--timer nil))

(defun ants-viewer--stop ()
  (ants-viewer--cancel-timer)
  (let ((process ants-viewer--process))
    ;; A replaced process must not update the new run, even in its sentinel.
    (setq ants-viewer--process nil)
    (when (process-live-p process)
      (delete-process process)))
  (when (buffer-live-p ants-viewer--stderr)
    (kill-buffer ants-viewer--stderr)))

(defun ants-viewer--status ()
  (or ants-viewer--terminal
      (cond ((not ants-viewer--start) "Waiting for stream")
            (ants-viewer--live "Live")
            (t "Replay"))))

(defun ants-viewer--render-posterior (step actions)
  (let ((exact (gethash "posterior" step))
        (approx (gethash "posterior_approx" step)))
    (if (not (or exact approx))
        (insert "Posterior: not exposed\n")
      (insert "Posterior by action:\n")
      (cl-loop for action in actions for i from 0
               for p = (nth i exact) for v = (nth i approx)
               do (insert (format "  %-12s" action))
               (when p (insert (format " %s" p)))
               (when v
                 (let ((filled (round (* 16 v))))
                   (insert (format " [%s%s] %.3f approx"
                                   (make-string filled ?#)
                                   (make-string (- 16 filled) ?.) v))))
               (insert "\n")))))

(defun ants-viewer--render ()
  (let* ((inhibit-read-only t)
         (entry (nth ants-viewer--index ants-viewer--frames))
         (frame (and entry (ants-viewer--frame-display entry)))
         (tick (and frame (gethash "t" frame)))
         (current-step (and tick (gethash tick ants-viewer--steps)))
         (previous-step (and tick (> tick 0) (not current-step)
                             (gethash (1- tick) ants-viewer--steps)))
         (step (or current-step previous-step))
         (status (ants-viewer--status)))
    ;; Header-line strings interpret % sequences; strings from the wire do not.
    (setq header-line-format
          (replace-regexp-in-string "%" "%%" (concat " Ant Farm | " status) t t))
    (erase-buffer)
    (insert "Ant Farm | " status "\n")
    (when ants-viewer--start
      (insert (format "%s  seed: %s  horizon: %s\n"
                      (gethash "world" ants-viewer--start)
                      (gethash "seed" ants-viewer--start)
                      (gethash "horizon" ants-viewer--start))))
    (when frame
      (let ((ant (gethash "ant" frame))
            (cargo (eq t (gethash "cargo" frame))))
        (insert "\n"
                (mapconcat (lambda (tile)
                             (format "[ %s%s ]" (upcase tile)
                                     (if (equal ant tile) (if cargo " @*" " @") "")))
                           (gethash "tiles" frame) "  ")
                "\n")
        (insert (format "Delivered: %d\n\nt: %d\n"
                        (ants-viewer--frame-deliveries entry) tick)))
      (when step
        ;; A step and its following frame can arrive in the same OS chunk.
        ;; Keep the action that explains the new frame visible while waiting.
        (when previous-step
          (insert (format "Last completed step: t=%d\n" (gethash "t" step))))
        (insert (format "Observation: %s\nSelected: %s\n"
                        (gethash "observation" step)
                        (or (gethash "selected" step) "none")))
        (when-let* ((effect (gethash "effect" step)))
          (insert "Effect: " effect "\n"))
        (insert "Beta: " (or (gethash "beta" step) "not exposed") "\n")
        (ants-viewer--render-posterior step (gethash "actions" ants-viewer--start))
        (when-let* ((elapsed (gethash "elapsed_ms" step)))
          (insert (format "Elapsed: %s ms\n" elapsed)))))
    (insert "\nn next  p previous  a auto-play  q quit\n")
    (set-buffer-modified-p nil)
    (goto-char (point-min))))

(defun ants-viewer--handle-start (event)
  (unless (and (not ants-viewer--start)
               (stringp (gethash "world" event))
               (integerp (gethash "seed" event))
               (integerp (gethash "horizon" event))
               (consp (gethash "actions" event))
               (cl-every #'stringp (gethash "actions" event)))
    (error "Invalid start event"))
  (setq ants-viewer--start event))

(defun ants-viewer--handle-frame (event)
  (let* ((tick (gethash "t" event))
         (tiles (gethash "tiles" event))
         (previous (car (last ants-viewer--frames)))
         (delivered (gethash "delivered" event)))
    (unless (and ants-viewer--start (eql tick (length ants-viewer--frames))
                 (consp tiles) (cl-every #'stringp tiles)
                 (member (gethash "ant" event) tiles)
                 (memq (gethash "cargo" event) '(t :false))
                 (memq delivered '(t :false)))
      (error "Invalid or out-of-order frame"))
    ;; The wire's delivered flag is a state, not a delivery event.  Count
    ;; transitions into the delivered state, using the newest frame, not cursor.
    (let* ((already (and previous (eq t (gethash "delivered" (ants-viewer--frame-display previous)))))
           (count (+ (if previous (ants-viewer--frame-deliveries previous) 0)
                     (if (and (eq delivered t) (not already)) 1 0))))
      (setq ants-viewer--frames
            (nconc ants-viewer--frames (list (ants-viewer--make-frame :display event :deliveries count))))
      (when ants-viewer--follow (setq ants-viewer--index tick)))))

(defun ants-viewer--handle-step (event)
  (let* ((tick (gethash "t" event))
         (actions (and ants-viewer--start (gethash "actions" ants-viewer--start)))
         (exact (gethash "posterior" event))
         (approx (gethash "posterior_approx" event)))
    (unless (and ants-viewer--start (integerp tick) (>= tick 0)
                 (not (gethash tick ants-viewer--steps))
                 (stringp (gethash "observation" event))
                 (or (null exact) (and (listp exact) (= (length actions) (length exact))
                                       (cl-every #'stringp exact)))
                 (or (null approx) (and (listp approx) (= (length actions) (length approx))
                                        (cl-every (lambda (v) (and (numberp v) (<= 0 v 1))) approx))))
      (error "Invalid or duplicate step"))
    (puthash tick event ants-viewer--steps)))

(defun ants-viewer--end-status (event)
  (let ((status (gethash "status" event))
        (verdicts (gethash "verdicts" event))
        (file (gethash "run_file" event))
        pairs)
    (unless (stringp status) (error "End event missing status"))
    (when (hash-table-p verdicts)
      (maphash (lambda (k v) (push (format "%s=%s" k v) pairs)) verdicts))
    (concat "End: " status
            (when-let* ((reason (gethash "reason" event))) (format " (%s)" reason))
            (cond (pairs (concat " | " (string-join (sort pairs #'string<) ", ")))
                  ((and (not ants-viewer--live) (hash-table-p verdicts))
                   " | replay: no engine verdict"))
            (when file (format " | Run: %s" file)))))

(defun ants-viewer--event (line)
  (let ((event (json-parse-string line :object-type 'hash-table :array-type 'list
                                  :null-object nil :false-object :false)))
    (unless (hash-table-p event) (error "Expected a JSON object"))
    (pcase (gethash "event" event)
      ("start" (ants-viewer--handle-start event))
      ("frame" (ants-viewer--handle-frame event))
      ("step" (ants-viewer--handle-step event))
      ("end" (setq ants-viewer--terminal (ants-viewer--end-status event)))
      ("error" (setq ants-viewer--terminal
                     (concat "Error: "
                             (when-let* ((status (gethash "status" event))) (format "%s: " status))
                             (or (gethash "reason" event) "unspecified")
                             (when-let* ((stage (gethash "stage" event))) (format " [%s]" stage))
                             (when-let* ((tick (gethash "t" event))) (format " at t=%s" tick)))))
      (_ (error "Unknown event type")))
    (ants-viewer--render)))

(defun ants-viewer--filter (process chunk)
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (when (eq process ants-viewer--process)
        (let ((text (concat ants-viewer--pending chunk))
              (offset 0))
          (while (and (not ants-viewer--terminal) (string-match "\n" text offset))
            (let* ((end (match-beginning 0))
                   (line (string-remove-suffix "\r" (substring text offset end))))
              (setq offset (1+ end))
              (condition-case err
                  (ants-viewer--event line)
                (error
                 (setq ants-viewer--terminal (format "Protocol error: %s" (error-message-string err)))
                 (ants-viewer--render)))))
          (setq ants-viewer--pending (if ants-viewer--terminal "" (substring text offset))))))))

(defun ants-viewer--sentinel (process _message)
  (when (and (memq (process-status process) '(exit signal failed closed))
             (buffer-live-p (process-buffer process)))
    (with-current-buffer (process-buffer process)
      (when (and (eq process ants-viewer--process) (not ants-viewer--terminal))
        (setq ants-viewer--terminal
              (if (string-empty-p ants-viewer--pending)
                  (format "Error: process %s (code %d) without an end event; see %s"
                          (process-status process) (process-exit-status process)
                          (buffer-name ants-viewer--stderr))
                "Protocol error: incomplete JSON line at process exit"))
        (setq ants-viewer--pending "")
        (ants-viewer--render)))))

(defun ants-viewer-next ()
  "Display the next frame; return to following if at the live edge."
  (interactive)
  (let ((last-index (1- (length ants-viewer--frames))))
    (when (< ants-viewer--index last-index) (cl-incf ants-viewer--index))
    (setq ants-viewer--follow (and ants-viewer--live (>= ants-viewer--index last-index))))
  (ants-viewer--render))

(defun ants-viewer-previous ()
  "Pause following or playing and display the previous retained frame."
  (interactive)
  (ants-viewer--cancel-timer)
  (setq ants-viewer--follow nil ants-viewer--index (max 0 (1- ants-viewer--index)))
  (ants-viewer--render))

(defun ants-viewer--advance (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (< ants-viewer--index (1- (length ants-viewer--frames)))
          (progn (cl-incf ants-viewer--index) (ants-viewer--render))
        (when ants-viewer--terminal (ants-viewer--cancel-timer))))))

(defun ants-viewer-auto-play ()
  "Toggle automatic playback forward from the displayed frame."
  (interactive)
  (if ants-viewer--timer
      (ants-viewer--cancel-timer)
    (setq ants-viewer--follow nil
          ants-viewer--timer (run-at-time ants-viewer-play-interval ants-viewer-play-interval
                                        #'ants-viewer--advance (current-buffer)))))

(defun ants-viewer-quit ()
  "Quit the viewer, stopping its process and discarding its in-memory history."
  (interactive)
  (quit-window t))

(defun ants-viewer--launch (live &rest args)
  (let ((root (file-name-as-directory (expand-file-name ants-viewer-futon2a-root)))
        (buffer (get-buffer-create "*ants*")))
    (unless (file-directory-p root)
      (user-error "Not a directory: %s" root))
    (with-current-buffer buffer
      (ants-viewer--stop)
      (ants-viewer-mode)
      (setq ants-viewer--live live ants-viewer--follow live
            ants-viewer--stderr (generate-new-buffer " *ants stderr*"))
      (setq-local default-directory root)
      (condition-case err
          (setq ants-viewer--process
                (make-process :name "ants-viewer" :buffer buffer :stderr ants-viewer--stderr
                              :command (append ants-viewer-command args)
                              :coding 'utf-8-unix :connection-type 'pipe :noquery t
                              :filter #'ants-viewer--filter :sentinel #'ants-viewer--sentinel))
        (file-error (setq ants-viewer--terminal (format "Error: %s" (error-message-string err)))))
      (ants-viewer--render))
    (pop-to-buffer buffer)))

;;;###autoload
(defun ants-viewer-watch (seed horizon)
  "Watch a live ants v2 run with SEED and HORIZON."
  (interactive (list (read-number "Seed: " 42) (read-number "Horizon: " 4)))
  (unless (and (integerp seed) (integerp horizon) (<= 1 horizon 4))
    (user-error "Use an integer seed and a horizon from 1 to 4"))
  (let* ((dir (expand-file-name "~/storage/ants-runs/"))
         (prefix (expand-file-name (format-time-string "ants-%Y%m%dT%H%M%S-%6N-" nil t) dir))
         (file (concat (make-temp-name prefix) ".edn")))
    (make-directory dir t)
    (ants-viewer--launch t "live" (number-to-string seed) (number-to-string horizon) file)))

;;;###autoload
(defun ants-viewer-replay (file)
  "Replay a saved ants v2 run FILE."
  (interactive (list (read-file-name "Saved ants run: " (expand-file-name
                                                        "~/storage/ants-runs/") nil t)))
  (let ((path (expand-file-name file)))
    (unless (and (file-regular-p path) (file-readable-p path))
      (user-error "Not a readable run file: %s" path))
    (ants-viewer--launch nil "replay" path)))

(provide 'ants-viewer)
;;; ants-viewer.el ends here
