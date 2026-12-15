;;; cretto.el --- Promises on the ports of a cartone, kept by RED  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0") (cartone "0.1.0"))

;;; Commentary:
;; The cretto is the net of fine cracks on an old painting.  The restorer reads it to know where
;; the painting suffers, and the cracks follow how it was made.  Here the painting is a system of
;; Cartone, and what is read are its requests: Rate, Errors, Duration, the method of the wires.
;;
;; A cretto is a system, the dialect that measures it, and promises.  A promise is written on a
;; port that something provides, as Cartone writes it: (PATH PORT . WORDS), where PATH is a unit
;; or a box.  The words are
;;
;;   :ok PERCENT     the requests that do not fail, as a percentage: 99.9
;;   :p99 MS         the time within which 99 requests in 100 are answered, in milliseconds
;;   :without PORTS  the ports the unit requires that the promise does not rest on (a cache,
;;                   a call made later, a fallback)
;;   :given t        a promise someone else keeps (a managed database, a vendor): it counts in
;;                   the algebra, and no alarm is made for it
;;
;; A promise on a port of a box is the promise of the port inside that feeds it: hiding does
;; not change a promise (`cretto-origin').  Everything else is a reading: what is wrong with
;; the promises (`cretto-check'), what to measure and when to wake someone (`cretto-red'), how
;; much budget is left and whether a plan may go on (`cretto-budget').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cartone)
(require 'cartone-check)
(require 'cartone-graph)

;;;; Terms

(defconst cretto-default-period 30
  "The period of a promise when it is not said, in days: its budget is of 30 days.")

(defun cretto (system measure promises &optional period)
  "The cretto of SYSTEM, measured by MEASURE, with PROMISES, over PERIOD days.
SYSTEM is a closed term of Cartone; MEASURE names a dialect of
`cretto-dialects', or is (NAME . SETTINGS), the dialect as it is installed;
a promise is (PATH PORT . WORDS).  PERIOD is the period of the budget of every
promise, in days: `cretto-default-period' if nil."
  (list 'cretto system measure promises (or period cretto-default-period)))

(cl-defun cretto* (system &key (measure 'linkerd) promises period)
  "The cretto of SYSTEM, with words: :measure, :promises, :period."
  (cretto system measure promises period))

(defun cretto-system (cretto) "The system of CRETTO." (nth 1 cretto))
(defun cretto-measure (cretto)
  "The dialect of CRETTO, as written: NAME or (NAME . SETTINGS)."
  (nth 2 cretto))
(defun cretto-promises (cretto) "The promises of CRETTO, as written." (nth 3 cretto))
(defun cretto-period (cretto) "The period of the budgets of CRETTO, in days." (nth 4 cretto))

(defconst cretto-windows
  '((page 2 60 5) (page 5 360 30) (ticket 10 4320 360))
  "The alarms of a promise, for each of its budgets, as the SRE workbook has them.
Each is (SEVERITY SHARE LONG SHORT): it fires when, at the speed seen over the
LONG and the SHORT window, in minutes, the LONG window would spend SHARE in a
hundred of the budget of the period.  `cretto-burns' says how fast that is.")

(defun cretto-least-period ()
  "The shortest period a budget can have, in days.
It is the longest window of `cretto-windows'."
  (ceiling (apply #'max (seq-map #'caddr cretto-windows)) 1440))

(defun cretto-with-promises (cretto promises)
  "CRETTO with PROMISES in place of its own: the same system, measure and period."
  (cretto (cretto-system cretto) (cretto-measure cretto) promises (cretto-period cretto)))

(defun cretto-with-measure (cretto measure)
  "CRETTO measured by MEASURE: the same system, promises and period."
  (cretto (cretto-system cretto) measure (cretto-promises cretto) (cretto-period cretto)))

(defun cretto-key (promise)
  "Where PROMISE is written: (PATH PORT)."
  (list (car promise) (cadr promise)))

(defun cretto-word (promise word)
  "The WORD of PROMISE: :ok, :p99, :without or :given."
  (plist-get (cddr promise) word))

(defun cretto-promise (cretto key)
  "The promise of CRETTO written at KEY, or nil."
  (seq-find (lambda (p) (equal (cretto-key p) key)) (cretto-promises cretto)))

(defun cretto-kept-p (promise)
  "Whether PROMISE is kept by the system, and so measured and alarmed."
  (not (cretto-word promise :given)))

;;;; The dialects that measure

(defconst cretto-linkerd-buckets
  '(1 2 3 4 5 10 20 30 40 50 100 200 300 400 500
      1000 2000 3000 4000 5000 10000 20000 30000 40000 50000)
  "The bounds, in milliseconds, of the buckets of response_latency_ms of Linkerd.")

(defconst cretto-traefik-buckets '(100 300 1200 5000)
  "The bounds, in milliseconds, of the buckets of Traefik's times, by default.
An installation may have others: they are a setting, (traefik :buckets ...).")

(defconst cretto-dialects
  `((linkerd :protocols (http) :buckets ,cretto-linkerd-buckets :per workload :sees all
             :requests "response_total" :failed (("classification" . "failure"))
             :times "response_latency_ms" :unit ms
             :inbound cretto--linkerd-inbound :outbound cretto--linkerd-outbound)
    (traefik :protocols (http) :buckets ,cretto-traefik-buckets :per port :sees world
             :requests "traefik_service_requests_total" :failed (("code" :regex "5.."))
             :times "traefik_service_request_duration_seconds" :unit s
             :inbound cretto--traefik-inbound))
  "The dialects a cretto is measured in, what each can see, and how it says it.
:protocols are those whose requests it counts; :buckets the bounds of its
histogram of times, in milliseconds, which a :p99 has to be one of; :per
workload, if it counts the requests of a unit together and not port by port;
:sees all, if it sees the wires inside, or world, if only those from the world.
:requests is the counter of the requests, and :failed the matchers that pick
the failed ones; :times the histogram of the times, whose bounds are in :unit,
ms or s.  :inbound gives the matchers of the requests that come in to a port,
of a function of its PATH and PORT; :outbound those from a node to another, of
a function of the two paths, if it :sees all.  A matcher is (LABEL . VALUE), or
\(LABEL :regex RE).")

(defconst cretto-settings '(:buckets)
  "The words of a dialect that an installation may set, in (NAME . SETTINGS).")

(defun cretto-dialect (name word)
  "The WORD of the dialect NAME, as the dialect has it."
  (plist-get (alist-get name cretto-dialects) word))

(defun cretto-measure-name (measure)
  "The name of the dialect of MEASURE, written NAME or (NAME . SETTINGS)."
  (if (consp measure) (car measure) measure))

(defun cretto-measured (measure word)
  "The WORD of the dialect of MEASURE, as installed.
It is the setting of MEASURE, if it has one, or the dialect's own."
  (let ((settings (and (consp measure) (cdr measure))))
    (if (plist-member settings word) (plist-get settings word)
      (cretto-dialect (cretto-measure-name measure) word))))

;;;; Percentages, as parts of a million

;; A percentage is written as a number, 99.95; it is reckoned in parts of a million, 999500, so
;; that a product of promises is a number, not a float that prints otherwise.

(defun cretto-ppm (percent)
  "PERCENT as parts of a million."
  (round (* percent 10000)))

(defun cretto-percent (ppm)
  "PPM as the percentage it is written as: 999500 is 99.95."
  (let ((whole (/ ppm 10000)) (rest (% ppm 10000)))
    (if (zerop rest) whole (/ ppm 10000.0))))

(defun cretto-percent-text (ppm)
  "PPM as a person reads it: 99.95%."
  (concat (string-trim-right (string-trim-right (format "%.4f" (/ ppm 10000.0)) "0+") "\\.") "%"))

(defun cretto-series (ppms)
  "The promise of PPMS one after the other: their product, rounded down once.
It does not depend on their order."
  (if (null ppms) 1000000
    (/ (apply #'* ppms) (expt 1000000 (1- (length ppms))))))

;;;; Where a promise lands

(defun cretto--term-at (system path)
  "The term of SYSTEM at PATH, a unit or a box; or nil.
PATH starts with the name of SYSTEM."
  (cond ((not (eq (car path) (cartone-name system))) nil)
        ((null (cdr path)) system)
        ((eq (car system) 'box)
         (let ((part (cartone-part system (cadr path))))
           (and part (cretto--term-at part (cdr path)))))))

(defun cretto--feeding (box sink)
  "The source of the wire of BOX that feeds SINK, or nil."
  (car (seq-find (lambda (wire) (equal (cadr wire) sink)) (nth 5 box))))

(defun cretto--source (system boxpath end)
  "The unit port that END, a source inside the box at BOXPATH, comes from.
\(PATH PORT), or nil."
  (pcase end
    (`(self ,required)
     (when (cdr boxpath)
       (let* ((parent (butlast boxpath))
              (source (cretto--feeding (cretto--term-at system parent)
                                       (list (car (last boxpath)) required))))
         (and source (cretto--source system parent source)))))
    (`(,part ,port) (cretto-origin system (append boxpath (list part)) port))))

(defun cretto-origin (system path port)
  "The unit port of SYSTEM where PORT, provided by the term at PATH, comes from.
\(PATH PORT) of a unit, or nil if there is no such port.  A box provides what
a wire inside brings to it, so a promise on a box is a promise on a unit."
  (pcase (cretto--term-at system path)
    ((and `(unit . ,_) unit) (and (assq port (nth 4 unit)) (list path port)))
    ((and `(box . ,_) box)
     (let ((source (and (assq port (nth 2 box)) (cretto--feeding box (list 'self port)))))
       (and source (cretto--source system path source))))))

;;;; What a promise rests on

(defun cretto-graph (cretto)
  "The graph of the system of CRETTO, as Cartone reads it."
  (cartone-graph (cretto-system cretto)))

(defun cretto-provider (graph path port)
  "Who feeds PORT, required by the node at PATH of GRAPH: (PATH PORT)."
  (seq-some (pcase-lambda (`(edge ,provider (,cpath ,cport) ,_))
              (and (equal cpath path) (eq cport port) provider))
            (nth 2 graph)))

(defun cretto-rests-on (graph origin without)
  "The ports that ORIGIN, a unit port of GRAPH, rests on.
They are who feeds each port its node requires, but those WITHOUT."
  (pcase-let ((`(node ,_ ,_ ,_ ,_ ,requires) (cartone-node graph (car origin))))
    (seq-keep (pcase-lambda (`(,port ,_))
                (unless (memq port without) (cretto-provider graph (car origin) port)))
              requires)))

(defun cretto-protocol (graph origin)
  "The protocol of ORIGIN, a unit port of GRAPH."
  (nth 1 (assq (cadr origin) (nth 4 (cartone-node graph (car origin))))))

(defun cretto-landed (cretto)
  "The promises of CRETTO where they land: (ORIGIN . PROMISE) each.
ORIGIN is the unit port, (PATH PORT).  A promise with no place is left out."
  (let ((system (cretto-system cretto)))
    (seq-keep (lambda (promise)
                (let ((origin (and (consp promise) (consp (cdr promise))
                                   (proper-list-p (car promise))
                                   (cretto-origin system (car promise) (cadr promise)))))
                  (and origin (cons origin promise))))
              (cretto-promises cretto))))

;;;; Changing the promises

(defun cretto-update (cretto key function)
  "CRETTO with the promise written at KEY replaced by FUNCTION of it."
  (cretto-with-promises cretto
                        (seq-map (lambda (p) (if (equal (cretto-key p) key) (funcall function p) p))
                                 (cretto-promises cretto))))

(defun cretto-set (promise word value)
  "PROMISE with WORD set to VALUE; with VALUE nil, without WORD.
A word that is there keeps its place; a new one goes at the end."
  (let* ((there (plist-member (cddr promise) word))
         (words (cl-loop for (w v) on (cddr promise) by #'cddr
                         append (cond ((not (eq w word)) (list w v))
                                      (value (list w value))))))
    (append (cretto-key promise) words (and value (not there) (list word value)))))

;;;; The source

(defun cretto-source (cretto &optional name)
  "The promises of CRETTO as they are written, with NAME for the system.
The period is written when it is not `cretto-default-period'."
  (format "(cretto* %s :measure '%S%s\n  :promises '(%s))"
          (or name "system") (cretto-measure cretto)
          (if (equal (cretto-period cretto) cretto-default-period) ""
            (format " :period %S" (cretto-period cretto)))
          (mapconcat #'prin1-to-string (cretto-promises cretto) "\n               ")))

(provide 'cretto)
;;; cretto.el ends here
