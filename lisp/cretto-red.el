;;; cretto-red.el --- What to measure, and when to wake someone  -*- lexical-binding: t; -*-

;;; Commentary:
;; RED is the method of the wires: Rate, Errors, Duration are said of requests, and a request
;; goes from who asks to who answers.  So what to watch is not guessed from the names of the
;; metrics: it is the wiring.  Each wire of the graph is watched by three series, if the
;; dialect can see its protocol (`cretto-wires'); the others are said, not hidden
;; (`cretto-unseen').
;;
;; Each promise that is kept has its alarms, and only those: errors and slowness, each read as
;; the speed at which the budget of 30 days is spent, over two windows at once (the burn rates
;; of the SRE workbook).  An alarm is a value (`cretto-alerts'); its PromQL is a reading of it,
;; and `cretto-fires-p' another, which the laws try.
;;
;; The resources are Prometheus Operator's: one PrometheusRule (`cretto-rule'), with the
;; recording rules of the wires and the alerting rules of the promises, in the namespace of the
;; system.  The dashboard is Grafana's (`cretto-quadro'): a row for each wire.
;;
;; The dialect, for now, is Linkerd's: response_total, with classification="failure" for the
;; errors, and response_latency_ms for the times.  Linkerd counts the requests of a workload,
;; not of a port, and the world's requests are those that come in to who provides.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cartone)
(require 'cartone-graph)
(require 'cartone-spolvero)
(require 'cretto)
(require 'cretto-check)

;;;; Names, as Cartone makes them

(defun cretto--namespace (path) "The namespace of the node at PATH." (mapconcat #'symbol-name (butlast path) "-"))
(defun cretto--workload (path) "The Deployment of the node at PATH." (symbol-name (car (last path))))
(defun cretto--dotted (path) "PATH with dots, as Cartone's labels write it." (mapconcat #'symbol-name path "."))

;;;; Selectors

(defun cretto--inbound (path)
  "The requests that come in to the node at PATH, as Linkerd labels them."
  `(("direction" . "inbound") ("namespace" . ,(cretto--namespace path))
    ("deployment" . ,(cretto--workload path))))

(defun cretto--outbound (consumer provider)
  "The requests from the node at CONSUMER to the node at PROVIDER."
  `(("direction" . "outbound") ("namespace" . ,(cretto--namespace consumer))
    ("deployment" . ,(cretto--workload consumer))
    ("dst_namespace" . ,(cretto--namespace provider)) ("dst_deployment" . ,(cretto--workload provider))))

(defun cretto--series (name selector &rest more)
  "The series NAME picked by SELECTOR and MORE matchers, as PromQL."
  (format "%s{%s}" name
          (mapconcat (pcase-lambda (`(,label . ,value)) (format "%s=%S" label value))
                     (append selector more) ",")))

(defun cretto--window (minutes)
  "MINUTES as PromQL writes a range: 5m, 1h, 3d."
  (cond ((zerop (% minutes 1440)) (format "%dd" (/ minutes 1440)))
        ((zerop (% minutes 60)) (format "%dh" (/ minutes 60)))
        (t (format "%dm" minutes))))

;;;; The wires

(defun cretto-wires (cretto)
  "The wires of CRETTO that are watched.
Each is (wire PROVIDER CONSUMER PROTOCOL SELECTOR).  They are the edges of
the graph whose protocol the dialect sees.  A wire to the world is read on the
requests that come in to who provides."
  (let ((protocols (cretto-dialect (cretto-measure cretto) :protocols)))
    (seq-keep (pcase-lambda (`(edge ,provider ,consumer ,protocol))
                (when (memq protocol protocols)
                  (list 'wire provider consumer protocol
                        (if (equal (car consumer) '(world))
                            (cretto--inbound (car provider))
                          (cretto--outbound (car consumer) (car provider))))))
              (nth 2 (cretto-graph cretto)))))

(defun cretto-unseen (cretto)
  "The edges of CRETTO that the dialect cannot see, as Cartone writes them."
  (let ((protocols (cretto-dialect (cretto-measure cretto) :protocols)))
    (seq-remove (lambda (edge) (memq (nth 3 edge) protocols)) (nth 2 (cretto-graph cretto)))))

(defun cretto--wire-labels (wire)
  "The labels of the series of WIRE."
  (pcase-let ((`(wire (,ppath ,pport) (,cpath ,cport) ,protocol ,_) wire))
    `((cretto_provider . ,(cretto--dotted ppath)) (cretto_provider_port . ,(symbol-name pport))
      (cretto_consumer . ,(cretto--dotted cpath)) (cretto_consumer_port . ,(symbol-name cport))
      (cretto_protocol . ,(symbol-name protocol)))))

(defconst cretto-red
  '((rate "cretto:wire_requests:rate5m" "reqps")
    (errors "cretto:wire_errors:rate5m" "reqps")
    (duration "cretto:wire_latency_ms:p99_5m" "ms"))
  "The three series of a wire: what each is, its name, its unit.")

(defun cretto-records (cretto)
  "The recording rules of the wires of CRETTO, three a wire.
Each is (record NAME EXPR LABELS)."
  (seq-mapcat
   (lambda (wire)
     (let ((selector (nth 4 wire)) (labels (cretto--wire-labels wire)))
       (seq-map (pcase-lambda (`(,what ,name ,_))
                  (list 'record name
                        (pcase what
                          ('rate (format "sum(rate(%s[5m]))" (cretto--series "response_total" selector)))
                          ('errors (format "sum(rate(%s[5m]))"
                                           (cretto--series "response_total" selector '("classification" . "failure"))))
                          ('duration (format "histogram_quantile(0.99, sum by (le) (rate(%s[5m])))"
                                             (cretto--series "response_latency_ms_bucket" selector))))
                        labels))
                cretto-red)))
   (cretto-wires cretto)))

;;;; The alarms

(defconst cretto-windows
  '((page 144 60 5 2) (page 60 360 30 5) (ticket 10 4320 360 10))
  "The alarms of a promise, for each of its budgets.
Each is (SEVERITY RATE LONG SHORT SHARE): it fires when the budget is spent
RATE tenths as fast as it lasts, over the LONG and the SHORT window, in minutes;
it fires before SHARE in a hundred of the budget of 30 days is gone.")

(defconst cretto-period (* 30 1440)
  "The period of a promise, in minutes: 30 days.")

(defun cretto--objectives (promise)
  "The objectives of PROMISE: (errors TARGET) and (slow TARGET), in ppm.
The p99 is an objective too: 99 requests in 100 within it."
  (list (list 'errors (cretto-ppm (cretto-word promise :ok)))
        (list 'slow 990000)))

(defun cretto--name (origin objective long)
  "The name of the alarm on ORIGIN, for OBJECTIVE, over LONG minutes."
  (format "cretto_%s_%s_%s_%s" (mapconcat #'symbol-name (car origin) "_") (cadr origin)
          objective (cretto--window long)))

(defun cretto-alerts (cretto)
  "The alarms of the kept promises of CRETTO.
Each is (alert NAME ORIGIN KEY OBJECTIVE TARGET SEVERITY RATE LONG SHORT P99):
TARGET in ppm, RATE in tenths, LONG and SHORT in minutes."
  (seq-mapcat
   (pcase-lambda (`(,origin . ,promise))
     (when (cretto-kept-p promise)
       (seq-mapcat (pcase-lambda (`(,objective ,target))
                     (seq-map (pcase-lambda (`(,severity ,rate ,long ,short ,_))
                                (list 'alert (cretto--name origin objective long) origin (cretto-key promise)
                                      objective target severity rate long short (cretto-word promise :p99)))
                              cretto-windows))
                   (cretto--objectives promise))))
   (cretto-landed cretto)))

(defun cretto--decimal (numerator denominator)
  "NUMERATOR over DENOMINATOR, a power of ten, as a decimal: 0.0072."
  (let* ((digits (1- (length (number-to-string denominator))))
         (text (format (format "%%d.%%0%dd" digits) (/ numerator denominator) (% numerator denominator))))
    (string-trim-right (string-trim-right text "0+") "\\.")))

(defun cretto-threshold (alert)
  "The error ratio above which ALERT fires, as a decimal."
  (pcase-let ((`(alert ,_ ,_ ,_ ,_ ,target ,_ ,rate . ,_) alert))
    (cretto--decimal (* rate (- 1000000 target)) 10000000)))

(defun cretto--ratio (alert minutes)
  "The error ratio of ALERT over MINUTES, as PromQL."
  (pcase-let* ((`(alert ,_ ,origin ,_ ,objective ,_ ,_ ,_ ,_ ,_ ,p99) alert)
               (selector (cretto--inbound (car origin)))
               (window (cretto--window minutes)))
    (pcase objective
      ('errors (format "sum(rate(%s[%s])) / sum(rate(%s[%s]))"
                       (cretto--series "response_total" selector '("classification" . "failure")) window
                       (cretto--series "response_total" selector) window))
      ('slow (format "1 - sum(rate(%s[%s])) / sum(rate(%s[%s]))"
                     (cretto--series "response_latency_ms_bucket" selector (cons "le" (number-to-string p99))) window
                     (cretto--series "response_latency_ms_count" selector) window)))))

(defun cretto-expr (alert)
  "ALERT as PromQL: both windows above the threshold."
  (pcase-let ((`(alert ,_ ,_ ,_ ,_ ,_ ,_ ,_ ,long ,short ,_) alert)
              (threshold (cretto-threshold alert)))
    (format "(%s) > %s and (%s) > %s"
            (cretto--ratio alert long) threshold (cretto--ratio alert short) threshold)))

(defun cretto-fires-p (alert ratio)
  "Whether ALERT fires when RATIO is the error ratio.
RATIO is a function of a window, in minutes."
  (pcase-let ((`(alert ,_ ,_ ,_ ,_ ,target ,_ ,rate ,long ,short ,_) alert))
    (let ((threshold (/ (* rate (- 1000000 target)) 1e7)))
      (and (> (funcall ratio long) threshold) (> (funcall ratio short) threshold)))))

(defun cretto-summary (alert)
  "What ALERT says to who is woken: in the words of the term."
  (pcase-let ((`(alert ,_ ,origin ,key ,objective ,target ,_ ,rate ,long ,_ ,p99) alert))
    (format "%s promises %s; over %s %s spending its budget %sas fast as it lasts: at this rate the budget of 30 days is gone in %d hours."
            (cretto--key-text key origin)
            (if (eq objective 'errors) (format "%s of the requests without errors" (cretto-percent-text target))
              (format "99 requests in 100 within %s ms" p99))
            (cretto--window long)
            (if (eq objective 'errors) "the errors are" "the slow requests are")
            (if (= rate 10) "" (format "%s times " (cretto--decimal rate 10)))
            (/ 7200 rate))))

;;;; The resources

(defun cretto-rule (cretto)
  "The PrometheusRule of CRETTO, as Cartone writes a resource."
  (let ((top (list (cartone-name (cretto-system cretto)))))
    `((apiVersion . "monitoring.coreos.com/v1") (kind . "PrometheusRule")
      (metadata . ((name . "cretto") (namespace . ,(symbol-name (car top)))
                   (labels . ((cretto.avit.io/system . ,(cretto--dotted top))))))
      (spec
       . ((groups
           . [((name . "cretto-wires")
               (rules . ,(vconcat (seq-map (pcase-lambda (`(record ,name ,expr ,labels))
                                             `((record . ,name) (expr . ,expr) (labels . ,labels)))
                                           (cretto-records cretto)))))
              ((name . "cretto-promises")
               (rules . ,(vconcat
                          (seq-map (lambda (alert)
                                     (pcase-let ((`(alert ,name ,origin ,_ ,objective ,_ ,severity . ,_) alert))
                                       `((alert . ,name) (expr . ,(cretto-expr alert))
                                         (labels . ((severity . ,(symbol-name severity))
                                                    (cretto_node . ,(cretto--dotted (car origin)))
                                                    (cretto_port . ,(symbol-name (cadr origin)))
                                                    (cretto_objective . ,(symbol-name objective))))
                                         (annotations . ((summary . ,(cretto-summary alert)))))))
                                   (cretto-alerts cretto)))))]))))))

(defun cretto-yaml (cretto)
  "The PrometheusRule of CRETTO, as YAML."
  (cartone-yaml (list (cretto-rule cretto))))

;;;; The dashboard

(defun cretto--wire-title (wire)
  "WIRE as a person reads it: web → payments/api · http."
  (pcase-let ((`(wire (,ppath ,_) (,cpath ,_) ,protocol ,_) wire))
    (format "%s → %s · %s"
            (if (equal cpath '(world)) "world" (cartone-path-text (cdr cpath)))
            (cartone-path-text (cdr ppath)) protocol)))

(defun cretto-quadro (cretto)
  "The dashboard of CRETTO, for Grafana, as an alist that `json-encode' writes.
A row for each wire, and in it its rate, its errors and its p99."
  (let ((name (symbol-name (cartone-name (cretto-system cretto)))) (y 0) panels)
    (dolist (wire (cretto-wires cretto))
      (push `((type . "row") (title . ,(cretto--wire-title wire)) (collapsed . :json-false)
              (gridPos . ((x . 0) (y . ,y) (w . 24) (h . 1))) (panels . []))
            panels)
      (cl-incf y)
      (seq-do-indexed
       (pcase-lambda (`(,what ,series ,unit) i)
         (push `((type . "timeseries") (title . ,(capitalize (symbol-name what)))
                 (gridPos . ((x . ,(* 8 i)) (y . ,y) (w . 8) (h . 6)))
                 (fieldConfig . ((defaults . ((unit . ,unit))) (overrides . [])))
                 (targets . [((refId . "A")
                              (expr . ,(format "%s{%s}" series
                                               (mapconcat (pcase-lambda (`(,label . ,value)) (format "%s=%S" label value))
                                                          (cretto--wire-labels wire) ","))))]))
               panels))
       cretto-red)
      (cl-incf y 6))
    `((title . ,(format "%s · RED" name)) (uid . ,(format "cretto-%s" name)) (schemaVersion . 39)
      (time . ((from . "now-6h") (to . "now"))) (tags . ["cretto"])
      (panels . ,(vconcat (nreverse panels))))))

(provide 'cretto-red)
;;; cretto-red.el ends here
