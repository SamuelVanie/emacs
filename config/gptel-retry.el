;;; gptel-retry.el --- Bounded, status-aware retries for gptel -*- lexical-binding: t; -*-

(require 'cl-lib)

(defgroup smv/gptel-retry nil
  "Retry transient gptel request failures."
  :group 'gptel)

(defcustom smv/gptel-retry-initial-delay 2.0
  "Initial retry delay, in seconds."
  :type 'number)

(defcustom smv/gptel-retry-maximum-delay 60.0
  "Maximum computed retry delay, in seconds.

This cap applies to locally computed exponential backoff.  A server-provided
Retry-After value should normally take precedence, if it is made available by
gptel."
  :type 'number)

(defcustom smv/gptel-retry-maximum-attempts 3
  "Maximum number of retries for one logical request.

The initial request is not counted as a retry.  Thus, a value of 5 permits at
most six total attempts."
  :type 'integer)

(defcustom smv/gptel-retry-jitter 0.25
  "Amount of proportional random jitter added to retry delays.

For example, 0.25 varies a computed delay by approximately plus or minus 25
percent.  Jitter prevents several buffers or clients from retrying at exactly
the same time."
  :type 'number)

(defcustom smv/gptel-retry-statuses
  '(401 408 425 429 500 502 503 504 529 200)
  "HTTP statuses that are normally safe to retry.

529 is used by Anthropic for overloaded API responses.  Status 409 is omitted
deliberately: some APIs use it for transient conflicts, while others use it for
permanent request-state errors."
  :type '(repeat integer))

(defvar-local smv/gptel-retry-attempt 0
  "Number of consecutive retry attempts in the current buffer.")

(defvar-local smv/gptel-retry-timer nil
  "Pending retry timer for the current buffer.")

(defvar-local smv/gptel-retry-generation 0
  "Generation used to invalidate retries belonging to older requests.")

(defvar-local smv/gptel-retry--fsm nil
  "Most recently submitted chat request that owns this buffer's retries.")

(defvar-local smv/gptel-retry--start nil
  "Beginning of the submitted prompt's accessible text or active region.")

(defun smv/gptel-retry--http-status (info)
  "Return INFO's HTTP status as an integer, or nil.

gptel currently exposes `:http-status' as a string, but accepting integers
makes this code tolerant of future changes."
  (let ((status (plist-get info :http-status)))
    (cond
     ((integerp status) status)
     ((and (stringp status)
           (string-match-p "\\`[0-9]+\\'" status))
      (string-to-number status))
     (t nil))))

(defun smv/gptel-retry--retryable-p (status)
  "Return non-nil when STATUS represents a transient failure.

A nil STATUS is treated as a transport-level failure, such as a timeout,
connection reset, DNS failure, or TLS interruption.  Such failures remain
bounded by `smv/gptel-retry-maximum-attempts'."
  (or (null status)
      (memq status smv/gptel-retry-statuses)))

(defun smv/gptel-retry--delay (attempt)
  "Return the jittered retry delay for ATTEMPT.

ATTEMPT starts at one for the first retry."
  (let* ((base
          (min smv/gptel-retry-maximum-delay
               (* smv/gptel-retry-initial-delay
                  (expt 2 (max 0 (1- attempt))))))
         ;; Produce a value in approximately [-1.0, 1.0].
         (unit-random (- (* 2.0 (/ (float (random 1000000)) 1000000.0))
                         1.0))
         (factor (+ 1.0 (* smv/gptel-retry-jitter unit-random))))
    ;; Never let jitter produce a negative delay.
    (max 0.1 (* base factor))))

(defun smv/gptel-retry-cancel ()
  "Cancel any pending gptel retry in the current buffer."
  (interactive)
  (when (timerp smv/gptel-retry-timer)
    (cancel-timer smv/gptel-retry-timer))
  (setq smv/gptel-retry-timer nil
        smv/gptel-retry-attempt 0
        smv/gptel-retry--fsm nil
        smv/gptel-retry--start nil)
  ;; Invalidate callbacks that may already have started.
  (cl-incf smv/gptel-retry-generation))

(defun smv/gptel-retry-reset (&rest _)
  "Reset retry state in the current buffer.

This can be attached to a successful-completion handler or called before a new
user-initiated request."
  (when (timerp smv/gptel-retry-timer)
    (cancel-timer smv/gptel-retry-timer))
  (setq smv/gptel-retry-timer nil
        smv/gptel-retry-attempt 0))

(defvar smv/gptel-retry--resending nil
  "Bound while starting another attempt for the current chat request.")

(defun smv/gptel-retry--track-request (&optional _prompt &rest arguments)
  "Remember the transcript boundary when a new chat request is submitted."
  (when-let* ((fsm (plist-get arguments :fsm))
              ((memq #'smv/gptel-retry-request
                     (alist-get 'ERRS (gptel-fsm-handlers fsm))))
              ((not (plist-get arguments :dry-run))))
    (with-current-buffer (or (plist-get arguments :buffer) (current-buffer))
      (unless smv/gptel-retry--resending (smv/gptel-retry-cancel))
      (setq smv/gptel-retry--fsm fsm
            smv/gptel-retry--start
            (copy-marker (if (use-region-p) (region-beginning) (point-min)))))))

(defun smv/gptel-retry--resend (buffer fsm end generation)
  "Resend FSM in BUFFER through its transcript END for GENERATION."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (= generation smv/gptel-retry-generation)
                 (eq fsm smv/gptel-retry--fsm)
                 smv/gptel-retry-timer)
        (setq smv/gptel-retry-timer nil)
        (when (and (eq (gptel-fsm-state fsm) 'ERRS)
                   (eq (marker-buffer end) buffer)
                   (eq (marker-buffer smv/gptel-retry--start) buffer)
                   (<= smv/gptel-retry--start end))
          (condition-case err
              (save-excursion
                (save-restriction
                  (widen)
                  ;; gptel-send normally advances over the word or punctuation
                  ;; at point.  Bound both its history reader and output marker
                  ;; to the transcript: even a same-line draft stays outside.
                  (narrow-to-region smv/gptel-retry--start end)
                  (goto-char (point-max))
                  (let ((mark-active nil) (smv/gptel-retry--resending t))
                    (gptel-send))))
            (error
             (smv/gptel-retry-reset)
             (message "gptel: retry could not be started: %s"
                      (error-message-string err)))))))))

(defun smv/gptel-retry-request (fsm)
  "Schedule a bounded retry for the chat request FSM after a transient error."
  (let* ((info (gptel-fsm-info fsm))
         (buffer (plist-get info :buffer))
         ;; :position normally stays at the *beginning* of the response.
         (end (or (plist-get info :tracking-marker) (plist-get info :position)))
         (status (smv/gptel-retry--http-status info)))
    (when (and (buffer-live-p buffer) (markerp end) (eq (marker-buffer end) buffer))
      (with-current-buffer buffer
        (when (and (eq fsm smv/gptel-retry--fsm)
                   (plist-get info :error) (not smv/gptel-retry-timer))
          (cond
           ((not (smv/gptel-retry--retryable-p status))
            (smv/gptel-retry-reset)
            (message "gptel: not retrying non-transient HTTP error %s" status))
           ((>= smv/gptel-retry-attempt smv/gptel-retry-maximum-attempts)
            (message "gptel: giving up after %d retries" smv/gptel-retry-attempt))
           (t
            (let* ((attempt (cl-incf smv/gptel-retry-attempt))
                   (delay (smv/gptel-retry--delay attempt)))
              (setq smv/gptel-retry-timer
                    (run-at-time delay nil #'smv/gptel-retry--resend
                                 buffer fsm (copy-marker end) smv/gptel-retry-generation))
              (message "gptel: transient failure; retry %d/%d scheduled in %.1fs"
                       attempt smv/gptel-retry-maximum-attempts delay)))))))))

;; Install without adding duplicate handlers when the configuration is
;; evaluated more than once.
(cl-pushnew #'smv/gptel-retry-request
            (alist-get 'ERRS gptel-send--handlers))

(defun smv/gptel-retry-cancel-on-abort (buffer)
  "Cancel pending retries for the BUFFER being aborted."
  (with-current-buffer (or buffer (current-buffer)) (smv/gptel-retry-cancel)))

(advice-add 'gptel-request :before #'smv/gptel-retry--track-request)
(advice-add 'gptel-abort :before #'smv/gptel-retry-cancel-on-abort)

;;; gptel-retry.el ends here
