;;; ants-viewer-test.el --- Tests for the ants JSON-line viewer -*- lexical-binding: t; -*-

(require 'ert)
(require 'ants-viewer)

;; Hand-written examples of the shared stdout contract.  No Clojure is run.
(defconst ants-viewer-test--start
  "{\"event\":\"start\",\"world\":\"ants/v2\",\"seed\":42,\"horizon\":4,\"actions\":[\"forage\",\"return\"],\"observations\":[\"home-cue\",\"food-cue\",\"cargo-cue\",\"delivery-cue\"]}")
(defconst ants-viewer-test--frame0
  "{\"event\":\"frame\",\"t\":0,\"tiles\":[\"home\",\"food\"],\"ant\":\"home\",\"cargo\":false,\"delivered\":false}")
(defconst ants-viewer-test--step0
  "{\"event\":\"step\",\"t\":0,\"observation\":\"home-cue\",\"selected\":\"forage\",\"posterior\":[\"73/100\",\"27/100\"],\"posterior_approx\":[0.73,0.27],\"beta\":\"1/1\",\"effect\":\"picked-up\",\"elapsed_ms\":812}")
(defconst ants-viewer-test--frame1
  "{\"event\":\"frame\",\"t\":1,\"tiles\":[\"home\",\"food\"],\"ant\":\"food\",\"cargo\":true,\"delivered\":false}")
(defconst ants-viewer-test--step1
  "{\"event\":\"step\",\"t\":1,\"observation\":\"cargo-cue\",\"selected\":\"return\",\"effect\":\"delivered-food\"}")
(defconst ants-viewer-test--frame2
  "{\"event\":\"frame\",\"t\":2,\"tiles\":[\"home\",\"food\"],\"ant\":\"home\",\"cargo\":false,\"delivered\":true}")
(defconst ants-viewer-test--frame3
  "{\"event\":\"frame\",\"t\":3,\"tiles\":[\"home\",\"food\"],\"ant\":\"home\",\"cargo\":false,\"delivered\":true}")
(defconst ants-viewer-test--frame4
  "{\"event\":\"frame\",\"t\":4,\"tiles\":[\"home\",\"food\"],\"ant\":\"home\",\"cargo\":false,\"delivered\":true}")
(defconst ants-viewer-test--last-step
  "{\"event\":\"step\",\"t\":4,\"observation\":\"delivery-cue\",\"selected\":null,\"effect\":null}")

(defmacro ants-viewer-test--with-viewer (live &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (ants-viewer-mode)
     (setq ants-viewer--live ,live ants-viewer--follow ,live
           ants-viewer--process (make-pipe-process :name "ants-test-pipe" :buffer (current-buffer)
                                                 :noquery t :sentinel #'ignore))
     (unwind-protect (progn ,@body)
       (ants-viewer--stop))))

(defun ants-viewer-test--feed (&rest lines)
  (ants-viewer--filter ants-viewer--process (concat (string-join lines "\n") "\n")))

(defun ants-viewer-test--shows (text)
  (string-match-p (regexp-quote text) (buffer-string)))

(ert-deftest ants-viewer-renders-fragmented-json-lines ()
  (ants-viewer-test--with-viewer t
    (let ((part (substring ants-viewer-test--start 0 31)))
      (ants-viewer--filter ants-viewer--process part)
      (should (equal ants-viewer--pending part))
      (should-not ants-viewer--start)
      (ants-viewer--filter ants-viewer--process
                          (concat (substring ants-viewer-test--start 31) "\r\n"
                                  ants-viewer-test--frame0 "\n" ants-viewer-test--step0))
      (should (ants-viewer-test--shows "[ HOME @ ]  [ FOOD ]"))
      (should-not (ants-viewer-test--shows "Observation:"))
      (ants-viewer--filter ants-viewer--process "\n")
      (should (equal ants-viewer--pending "")))
    (dolist (text '("t: 0" "Observation: home-cue" "Selected: forage"
                    "Effect: picked-up" "Beta: 1/1" "73/100 [############....]"
                    "27/100 [####............]" "Elapsed: 812 ms"))
      (should (ants-viewer-test--shows text)))
    (should (equal header-line-format " Ant Farm | Live"))))

(ert-deftest ants-viewer-live-history-and-delivered-transitions ()
  (ants-viewer-test--with-viewer t
    (ants-viewer-test--feed ants-viewer-test--start ants-viewer-test--frame0 ants-viewer-test--step0
                            ants-viewer-test--frame1)
    (should (ants-viewer-test--shows "[ HOME ]  [ FOOD @* ]"))
    (should (ants-viewer-test--shows "Last completed step: t=0\nObservation: home-cue"))
    (ants-viewer-test--feed ants-viewer-test--step1)
    (should-not (ants-viewer-test--shows "Last completed step:"))
    (should (ants-viewer-test--shows "Observation: cargo-cue"))
    (should (ants-viewer-test--shows "Beta: not exposed\nPosterior: not exposed\n"))
    (should-not (ants-viewer-test--shows "Posterior by action:"))
    (ants-viewer-previous)
    (ants-viewer-test--feed ants-viewer-test--frame2 ants-viewer-test--frame3)
    (should (ants-viewer-test--shows "t: 0"))
    (should (ants-viewer-test--shows "Delivered: 0"))
    (dotimes (_ 3) (ants-viewer-next))
    (should ants-viewer--follow)
    (should (ants-viewer-test--shows "t: 3"))
    (should (ants-viewer-test--shows "Delivered: 1"))
    (ants-viewer-test--feed ants-viewer-test--frame4 ants-viewer-test--last-step
                            "{\"event\":\"end\",\"status\":\"ok\",\"verdicts\":{\"run\":\"valid\"},\"run_file\":\"/tmp/ants.edn\"}")
    (should (ants-viewer-test--shows "Selected: none"))
    (should-not (ants-viewer-test--shows "Effect:"))
    (should (ants-viewer-test--shows "Delivered: 1"))
    (should (string-match-p "End: ok.*run=valid.*ants.edn" header-line-format))))

(ert-deftest ants-viewer-live-step-without-optional-telemetry ()
  (ants-viewer-test--with-viewer t
    (ants-viewer-test--feed ants-viewer-test--start ants-viewer-test--frame0
                            "{\"event\":\"step\",\"t\":0,\"observation\":\"home-cue\",\"selected\":\"forage\",\"elapsed_ms\":220}")
    (should (equal header-line-format " Ant Farm | Live"))
    (should (ants-viewer-test--shows "Observation: home-cue\nSelected: forage\nBeta: not exposed\nPosterior: not exposed\nElapsed: 220 ms\n"))
    (should-not (ants-viewer-test--shows "Posterior by action:"))))

(ert-deftest ants-viewer-replay-end-with-empty-verdicts ()
  (ants-viewer-test--with-viewer nil
    (ants-viewer-test--feed ants-viewer-test--start ants-viewer-test--frame0
                            "{\"event\":\"end\",\"status\":\"ok\",\"verdicts\":{},\"run_file\":\"/tmp/ants.edn\"}")
    (let ((status "End: ok | replay: no engine verdict | Run: /tmp/ants.edn"))
      (should (equal header-line-format (concat " Ant Farm | " status)))
      (should (ants-viewer-test--shows status)))))

(ert-deftest ants-viewer-replay-steps-and-auto-plays-with-terminal-visible ()
  (ants-viewer-test--with-viewer nil
    (ants-viewer-test--feed ants-viewer-test--start ants-viewer-test--frame0 ants-viewer-test--frame1
                            ants-viewer-test--frame2
                            "{\"event\":\"end\",\"status\":\"indeterminate\",\"reason\":\"uncertified\",\"run_file\":null}")
    (should (ants-viewer-test--shows "t: 0"))
    (ants-viewer-next)
    (should (ants-viewer-test--shows "t: 1"))
    (ants-viewer-previous)
    (ants-viewer-previous)
    (should (ants-viewer-test--shows "t: 0"))
    (let ((ants-viewer-play-interval 60))
      (ants-viewer-auto-play)
      (should (timerp ants-viewer--timer))
      (dotimes (_ 3) (ants-viewer--advance (current-buffer)))
      (should-not ants-viewer--timer))
    (should (ants-viewer-test--shows "t: 2"))
    (should (string-match-p "End: indeterminate (uncertified)" header-line-format))))

(ert-deftest ants-viewer-error-is-visible-and-not-overwritten ()
  (ants-viewer-test--with-viewer nil
    (ants-viewer-test--feed ants-viewer-test--start ants-viewer-test--frame0
                            "{\"event\":\"error\",\"stage\":\"replay\",\"status\":\"refused\",\"reason\":\"observation-mismatch\",\"t\":0}"
                            "{\"event\":\"end\",\"status\":\"ok\"}")
    (should (ants-viewer-test--shows "Error: refused: observation-mismatch [replay] at t=0"))
    (should (string-match-p "Error: refused" header-line-format))
    (should-not (ants-viewer-test--shows "End: ok"))))

(ert-deftest ants-viewer-rejects-posterior-not-indexed-by-actions ()
  (ants-viewer-test--with-viewer t
    (ants-viewer-test--feed ants-viewer-test--start ants-viewer-test--frame0
                            "{\"event\":\"step\",\"t\":0,\"observation\":\"home-cue\",\"selected\":\"forage\",\"posterior\":[\"1/4\",\"1/4\",\"1/4\",\"1/4\"]}")
    (should (string-match-p "Protocol error: Invalid or duplicate step" header-line-format))
    (should-not (ants-viewer-test--shows "Posterior by action:"))))

(ert-deftest ants-viewer-truncated-stream-is-a-protocol-error ()
  (ants-viewer-test--with-viewer t
    (ants-viewer-test--feed ants-viewer-test--start)
    (ants-viewer--filter ants-viewer--process "{\"event\":")
    (let ((process ants-viewer--process))
      (delete-process process)
      (ants-viewer--sentinel process "closed"))
    (should (string-match-p "Protocol error: incomplete JSON line" header-line-format))))

;;; ants-viewer-test.el ends here
