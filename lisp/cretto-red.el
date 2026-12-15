;;; cretto-red.el --- What to measure, and when to wake someone  -*- lexical-binding: t; -*-

;;; Commentary:
;; RED is the method of the wires: Rate, Errors, Duration are said of requests, and a request
;; goes from who asks to who answers.  So what to watch is not guessed from the names of the
;; metrics: it is the wiring.  Each wire of the graph is watched by three series, if the
;; dialect can see its protocol (`cretto-wires'); the others are said, not hidden
;; (`cretto-unseen').
;;
;; Each promise that is kept has its alarms, and only those: errors and slowness, each read as
;; the speed at which the budget of the period is spent, over two windows at once (the burn
;; rates of the SRE workbook, `cretto-burns').  An alarm is a value (`cretto-alerts'); its
;; PromQL is a reading of it, and `cretto-fires-p' another, which the laws try.
;;
;; The resources are Prometheus Operator's: one PrometheusRule (`cretto-rule'), with the
;; recording rules of the wires and the alerting rules of the promises, in the namespace of the
;; system.  The dashboard is Grafana's (`cretto-quadro'): a row for each wire.
;;
;; What the series are called, and which wires can be seen, is the dialect's
;; (`cretto-dialects').  Linkerd sees every wire, from who asks to who answers, and counts the
;; requests of a workload, not of a port.  Traefik sees only the wires from the world, the
;; requests that come in through an Ingress, and counts them by the port of the Service.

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

;;;; The selectors of the dialects

(defun cretto--linkerd-inbound (path _port)
  "The requests that come in to the node at PATH, as Linkerd labels them.
All its ports together: Linkerd counts a workload."
  `(("direction" . "inbound") ("namespace" . ,(cretto--namespace path))
    ("deployment" . ,(cretto--workload path))))

(defun cretto--linkerd-outbound (consumer provider)
  "The requests from the node at CONSUMER to the node at PROVIDER, for Linkerd."
  `(("direction" . "outbound") ("namespace" . ,(cretto--namespace consumer))
    ("deployment" . ,(cretto--workload consumer))
    ("dst_namespace" . ,(cretto--namespace provider)) ("dst_deployment" . ,(cretto--workload provider))))

(defun cretto--traefik-inbound (path port)
  "The requests from the world to PORT of the node at PATH, for Traefik.
Traefik names the service of an Ingress after the namespace, the Service and its
port, which Cartone names after the node and the port; @kubernetes is the
provider of Ingresses."
  `(("service" . ,(format "%s-%s-%s@kubernetes" (cretto--namespace path) (cretto--workload path) port))))

(defun cretto--selector (measure word &rest args)
  "The matchers that the selector WORD of the dialect of MEASURE gives of ARGS."
  (apply (cretto-measured measure word) args))

(defun cretto--series (name selector &rest more)
  "The series NAME picked by SELECTOR and MORE matchers, as PromQL."
  (format "%s{%s}" name
          (mapconcat (lambda (matcher)
                       (pcase matcher
                         (`(,label :regex ,re) (format "%s=~%S" label re))
                         (`(,label . ,value) (format "%s=%S" label value))))
                     (append selector more) ",")))

(defun cretto--le (measure ms)
  "The bound MS, in milliseconds, as the dialect of MEASURE writes it in le."
  (if (eq (cretto-measured measure :unit) 's)
      (cretto--decimal ms 1000)
    (number-to-string ms)))

(defun cretto--window (minutes)
  "MINUTES as PromQL writes a range: 5m, 1h, 3d."
  (cond ((zerop (% minutes 1440)) (format "%dd" (/ minutes 1440)))
        ((zerop (% minutes 60)) (format "%dh" (/ minutes 60)))
        (t (format "%dm" minutes))))

(defun cretto--decimal (numerator denominator)
  "NUMERATOR over DENOMINATOR, a power of ten, as a decimal: 0.0072."
  (let* ((digits (1- (length (number-to-string denominator))))
         (text (format (format "%%d.%%0%dd" digits) (/ numerator denominator) (% numerator denominator))))
    (string-trim-right (string-trim-right text "0+") "\\.")))

;;;; The wires

(defun cretto-seen-p (measure edge)
  "Whether the dialect of MEASURE sees EDGE of a graph.
It sees its protocol, and from where it comes: inside, or from the world."
  (and (memq (nth 3 edge) (cretto-measured measure :protocols))
       (or (eq (cretto-measured measure :sees) 'all)
           (equal (car (nth 2 edge)) '(world)))))

(defun cretto-wires (cretto)
  "The wires of CRETTO that are watched.
Each is (wire PROVIDER CONSUMER PROTOCOL SELECTOR).  They are the edges of
the graph that the dialect sees.  A wire to the world is read on the requests
that come in to who provides."
  (let ((measure (cretto-measure cretto)))
    (seq-keep (lambda (edge)
                (pcase-let ((`(edge ,provider ,consumer ,protocol) edge))
                  (when (cretto-seen-p measure edge)
                    (list 'wire provider consumer protocol
                          (if (equal (car consumer) '(world))
                              (cretto--selector measure :inbound (car provider) (cadr provider))
                            (cretto--selector measure :outbound (car consumer) (car provider)))))))
              (nth 2 (cretto-graph cretto)))))

(defun cretto-unseen (cretto)
  "The edges of CRETTO that the dialect cannot see, as Cartone writes them."
  (seq-remove (lambda (edge) (cretto-seen-p (cretto-measure cretto) edge))
              (nth 2 (cretto-graph cretto))))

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
  "The three series of a wire: what each is, its name, its unit.
They are the same in every dialect: the p99 is in milliseconds.")

(defun cretto-records (cretto)
  "The recording rules of the wires of CRETTO, three a wire.
Each is (record NAME EXPR LABELS)."
  (let* ((measure (cretto-measure cretto))
         (requests (cretto-measured measure :requests))
         (times (concat (cretto-measured measure :times) "_bucket"))
         ;; The p99 is said in milliseconds, whatever the unit of the dialect.
         (scale (if (eq (cretto-measured measure :unit) 's) "1000 * " "")))
    (seq-mapcat
     (lambda (wire)
       (let ((selector (nth 4 wire)) (labels (cretto--wire-labels wire)))
         (seq-map (pcase-lambda (`(,what ,name ,_))
                    (list 'record name
                          (pcase what
                            ('rate (format "sum(rate(%s[5m]))" (cretto--series requests selector)))
                            ('errors (format "sum(rate(%s[5m]))"
                                             (apply #'cretto--series requests selector
                                                    (cretto-measured measure :failed))))
                            ('duration (format "%shistogram_quantile(0.99, sum by (le) (rate(%s[5m])))"
                                               scale (cretto--series times selector))))
                          labels))
                  cretto-red)))
     (cretto-wires cretto))))

;;;; The alarms

(defun cretto-burns (days)
  "The alarms of a promise whose budget is of DAYS days, with their speed.
Each is (SEVERITY RATE LONG SHORT): it fires when the budget is spent RATE
hundredths as fast as it lasts, over the LONG and the SHORT window.  RATE is
SHARE of the period over LONG, rounded down, so the alarm fires no later than
SHARE is gone; and it is at least 100, so that a promise kept just so wakes no
one.  Over 30 days the speeds are the workbook's: 14.4, 6 and 1."
  (seq-map (pcase-lambda (`(,severity ,share ,long ,short))
             (list severity (max 100 (/ (* share days 1440) long)) long short))
           cretto-windows))

(defun cretto-share (days rate long)
  "The share of a budget of DAYS days, in a hundred, RATE spends in LONG minutes.
It is the share an alarm is for: at most the share of `cretto-windows', and
more only where the speed could not go lower."
  (/ (* rate long) (* days 1440.0)))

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
Each is (alert NAME ORIGIN KEY OBJECTIVE TARGET SEVERITY RATE LONG SHORT P99
DAYS MEASURE): TARGET in ppm, RATE in hundredths, LONG and SHORT in minutes,
DAYS the period of the budget, MEASURE the dialect that reads it.  An alarm
carries what it needs to be read: its PromQL is of the alarm alone."
  (let ((days (cretto-period cretto)) (measure (cretto-measure cretto)))
    (seq-mapcat
     (pcase-lambda (`(,origin . ,promise))
       (when (cretto-kept-p promise)
         (seq-mapcat (pcase-lambda (`(,objective ,target))
                       (seq-map (pcase-lambda (`(,severity ,rate ,long ,short))
                                  (list 'alert (cretto--name origin objective long) origin (cretto-key promise)
                                        objective target severity rate long short (cretto-word promise :p99)
                                        days measure))
                                (cretto-burns days)))
                     (cretto--objectives promise))))
     (cretto-landed cretto))))

(defun cretto-threshold (alert)
  "The error ratio above which ALERT fires, as a decimal."
  (pcase-let ((`(alert ,_ ,_ ,_ ,_ ,target ,_ ,rate . ,_) alert))
    (cretto--decimal (* rate (- 1000000 target)) 100000000)))

(defun cretto--ratio (alert minutes)
  "The error ratio of ALERT over MINUTES, as PromQL."
  (pcase-let* ((`(alert ,_ ,origin ,_ ,objective ,_ ,_ ,_ ,_ ,_ ,p99 ,_ ,measure) alert)
               (selector (cretto--selector measure :inbound (car origin) (cadr origin)))
               (requests (cretto-measured measure :requests))
               (times (cretto-measured measure :times))
               (window (cretto--window minutes)))
    (pcase objective
      ('errors (format "sum(rate(%s[%s])) / sum(rate(%s[%s]))"
                       (apply #'cretto--series requests selector (cretto-measured measure :failed)) window
                       (cretto--series requests selector) window))
      ('slow (format "1 - sum(rate(%s[%s])) / sum(rate(%s[%s]))"
                     (cretto--series (concat times "_bucket") selector (cons "le" (cretto--le measure p99))) window
                     (cretto--series (concat times "_count") selector) window)))))

(defun cretto-expr (alert)
  "ALERT as PromQL: both windows above the threshold."
  (pcase-let ((`(alert ,_ ,_ ,_ ,_ ,_ ,_ ,_ ,long ,short . ,_) alert)
              (threshold (cretto-threshold alert)))
    (format "(%s) > %s and (%s) > %s"
            (cretto--ratio alert long) threshold (cretto--ratio alert short) threshold)))

(defun cretto-fires-p (alert ratio)
  "Whether ALERT fires when RATIO is the error ratio.
RATIO is a function of a window, in minutes."
  (pcase-let ((`(alert ,_ ,_ ,_ ,_ ,target ,_ ,rate ,long ,short . ,_) alert))
    (let ((threshold (/ (* rate (- 1000000 target)) 1e8)))
      (and (> (funcall ratio long) threshold) (> (funcall ratio short) threshold)))))

(defun cretto-summary (alert)
  "What ALERT says to who is woken: in the words of the term."
  (pcase-let ((`(alert ,_ ,origin ,key ,objective ,target ,_ ,rate ,long ,_ ,p99 ,days ,_) alert))
    (format "%s promises %s; over %s %s spending its budget %sas fast as it lasts: at this rate the budget of %d days is gone in %d hours."
            (cretto--key-text key origin)
            (if (eq objective 'errors) (format "%s of the requests without errors" (cretto-percent-text target))
              (format "99 requests in 100 within %s ms" p99))
            (cretto--window long)
            (if (eq objective 'errors) "the errors are" "the slow requests are")
            (if (= rate 100) "" (format "%s times " (cretto--decimal rate 100)))
            days (/ (* days 24 100) rate))))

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
