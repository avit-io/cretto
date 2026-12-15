;;; cretto-budget.el --- How much a promise may still fail, and whether a plan may go on  -*- lexical-binding: t; -*-

;;; Commentary:
;; A promise of 99.9% lets one request in a thousand fail: that is its budget, over the period
;; of the cretto, 30 days if it is not said (`cretto-period').  What has been spent is read from
;; the counts of the period (`cretto-budget'); the readings are values, brought by whoever asks
;; Prometheus, so here nothing is asked of anyone: that the period is kept there is theirs to
;; see.
;;
;; The gate (`cretto-gate') is the policy of the budget, as a plan reads it: while a promise
;; has budget left, a change may go out; when one has spent it all, the plan stops there, and
;; says why in the words of the term.  A promise that cannot be read stops it too: what cannot
;; be said is not said to be well.  This is where Concione comes in: its plan asks the gate
;; before it applies.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'cartone)
(require 'cartone-check)
(require 'cretto)
(require 'cretto-check)

(defun cretto-reading (readings key)
  "The reading of the promise written at KEY, among READINGS.
A reading is (KEY :total N :failed N :slow N): the requests of the period, those
that failed, and those that took longer than the p99."
  (cdr (seq-find (lambda (r) (equal (car r) key)) readings)))

(defun cretto-spent (target bad total)
  "The budget of TARGET, in ppm, spent by BAD requests in TOTAL, in ppm of it.
A million is all of it.  A budget of nothing, a promise of 100% or a period
with no requests, is spent all by one bad request, and not at all by none."
  (cond ((zerop bad) 0)
        ((or (zerop total) (= target 1000000)) 1000000)
        (t (/ (* bad 1000000 1000000) (* total (- 1000000 target))))))

(defun cretto-budget (cretto readings)
  "The budgets of the kept promises of CRETTO, by READINGS.
Each is (budget KEY OBJECTIVE TARGET BAD TOTAL SPENT); SPENT in ppm of the
budget, nil if there is no reading."
  (seq-mapcat
   (lambda (promise)
     (when (cretto-kept-p promise)
       (let* ((key (cretto-key promise))
              (reading (cretto-reading readings key))
              (total (plist-get reading :total)))
         (seq-map (pcase-lambda (`(,objective ,target ,word))
                    (let ((bad (plist-get reading word)))
                      (list 'budget key objective target bad total
                            (and (natnump total) (natnump bad) (<= bad total)
                                 (cretto-spent target bad total)))))
                  (list (list 'errors (cretto-ppm (cretto-word promise :ok)) :failed)
                        (list 'slow 990000 :slow))))))
   (cretto-promises cretto)))

(defun cretto-gate (cretto readings)
  "Whether a plan on CRETTO may go on, by READINGS.
Nil if it may, or the problems that stop it.  A promise that has spent its
budget stops it, and so does one with no reading."
  (let ((budgets (cretto-budget cretto readings)))
    (append
     ;; One problem for a promise that cannot be read, whatever it cannot be read for.
     (seq-map (lambda (key) (cartone-problem 'unread :at (car key) :key key))
              (seq-uniq (seq-keep (lambda (b) (and (null (nth 6 b)) (nth 1 b))) budgets)))
     (seq-keep (pcase-lambda (`(budget ,key ,objective ,target ,bad ,total ,spent))
                 (when (and spent (>= spent 1000000))
                   (cartone-problem 'spent :at (car key) :key key :objective objective
                                    :target target :bad bad :total total :spent spent
                                    :days (cretto-period cretto))))
               budgets))))

(defun cretto--objective-text (objective target)
  "The OBJECTIVE of TARGET as words."
  (if (eq objective 'errors)
      (format "%s of the requests without errors" (cretto-percent-text target))
    "99 requests in 100 within its p99"))

(cartone-deftext spent "a budget spent" (key objective target bad total spent days)
  (format "The promise at %s, %s, has spent %s of its budget of %d days: %d requests of %d were %s, and %d were allowed."
          (cretto--key-text key) (cretto--objective-text objective target)
          (cretto-percent-text spent) days bad total (if (eq objective 'errors) "errors" "slow")
          (/ (* total (- 1000000 target)) 1000000))
  "The plan stops here: what goes out now could only spend more. What mends it goes out by hand, or the plan waits for the budget to come back.")

(cartone-deftext unread "a budget that cannot be read" (key)
  (format "The promise at %s has no reading of its requests, its errors and its slow ones: how much of its budget is spent cannot be said."
          (cretto--key-text key))
  "The plan stops here: what cannot be said is not said to be well. Read the counts of the period, and ask again.")

(provide 'cretto-budget)
;;; cretto-budget.el ends here
