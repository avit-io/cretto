;;; cretto-check.el --- What is wrong with the promises, said so that it can be mended  -*- lexical-binding: t; -*-

;;; Commentary:
;; The problems of a cretto are values, as those of Cartone, and are said by the same means
;; (`cartone-text'): where, what was found and what was expected, one cause one problem, and
;; the mend when it is one.  The problems of the system itself are Cartone's, and come first.
;;
;; The algebra is local, as a type is: each promise is checked against what the ports it rests
;; on promise, not against what they will turn out to be.  In series the good requests
;; multiply, so a promise is at most the product of those it rests on; and the times add, so
;; its p99 is at least their sum.  The second is a rule of design, not of statistics: the
;; quantiles of a sum are not the sum of the quantiles.  It holds as a budget: who answers
;; after asking two others cannot promise to be quicker than both.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cartone)
(require 'cartone-check)
(require 'cartone-graph)
(require 'cretto)

;;;; The form of a promise

(defun cretto--path-p (path)
  "Whether PATH is written as a path: a list of symbols, not empty."
  (and (consp path) (proper-list-p path) (seq-every-p #'symbolp path)))

(defun cretto--form (promise)
  "Why PROMISE is not written as a promise, or nil."
  (cond
   ((not (and (proper-list-p promise) (>= (length promise) 2)
              (cretto--path-p (car promise)) (symbolp (cadr promise))))
    "A promise is (PATH PORT . WORDS): the path of a unit or a box, as a list, and a port it provides.")
   ((cl-oddp (length (cddr promise)))
    "Its words go in pairs: a word and its value.")
   ((seq-some (lambda (w) (not (memq w '(:ok :p99 :without :given))))
              (cl-loop for w in (cddr promise) by #'cddr collect w))
    "Its words are :ok, :p99, :without and :given.")
   ((not (let ((ok (cretto-word promise :ok))) (and (numberp ok) (< 0 ok) (<= ok 100))))
    ":ok is the percentage of the requests that do not fail: a number above 0 and at most 100.")
   ((not (let ((p99 (cretto-word promise :p99))) (and (natnump p99) (> p99 0))))
    ":p99 is the time, in whole milliseconds, within which 99 requests in 100 are answered.")
   ((not (let ((without (cretto-word promise :without)))
           (and (proper-list-p without) (seq-every-p #'symbolp without))))
    ":without is a list of the ports the unit requires that the promise does not rest on.")
   ((not (memq (cretto-word promise :given) '(nil t)))
    ":given is t, for a promise someone else keeps, or it is not there.")))

;;;; The form of the measure and of the period

(defun cretto--measure-form (measure)
  "Why MEASURE is not written as a measure, or nil."
  (let ((settings (and (consp measure) (cdr measure))))
    (cond
     ((not (or (symbolp measure) (and (proper-list-p measure) (symbolp (car measure)))))
      "A measure is the name of a dialect, or (NAME . SETTINGS): the dialect as it is installed.")
     ((cl-oddp (length settings))
      "Its settings go in pairs: a word and its value.")
     ((seq-some (lambda (w) (not (memq w cretto-settings)))
                (cl-loop for w in settings by #'cddr collect w))
      (format "Its settings are %s." (cartone--list (seq-map #'symbol-name cretto-settings))))
     ((and (plist-member settings :buckets)
           (let ((buckets (plist-get settings :buckets)))
             (not (and (consp buckets) (proper-list-p buckets)
                       (seq-every-p (lambda (b) (and (natnump b) (> b 0))) buckets)
                       (equal buckets (seq-uniq (sort (copy-sequence buckets) #'<)))))))
      ":buckets are the bounds of the histogram of times, in whole milliseconds, from the least up."))))

(defun cretto--period-form (period)
  "Why PERIOD is not the period of a budget, or nil."
  (unless (and (natnump period) (>= period (cretto-least-period)))
    (format "The period is in whole days, and at least %d: the slowest alarm looks back that far, and a budget shorter than its window cannot be read by it."
            (cretto-least-period))))

;;;; The place of a promise

(defun cretto--provides (term)
  "The names of the ports TERM provides."
  (seq-map #'car (car (cartone-interface term))))

(defun cretto--no-place (system promise)
  "The problem of PROMISE, well formed, that lands nowhere in SYSTEM."
  (pcase-let* ((`(,path ,port) (cretto-key promise))
               (depth (seq-find (lambda (n) (cretto--term-at system (seq-take path n)))
                                (number-sequence (length path) 1 -1)))
               (prefix (and depth (seq-take path depth)))
               (key (cretto-key promise)))
    (cond
     ;; The path is there, and the port is not.
     ((equal prefix path)
      (let* ((term (cretto--term-at system path))
             (ports (cretto--provides term))
             (guess (cartone-guess port ports)))
        (apply #'cartone-problem 'no-place :at path :key key :what 'port :name port :names ports
               :guess guess
               (and guess (list :fix (list 'rekey key (list path guess)))))))
     ;; The path goes below a unit, or starts elsewhere.
     ((or (null prefix) (eq (car (cretto--term-at system prefix)) 'unit))
      (cartone-problem 'no-place :at (or prefix (list (cartone-name system))) :key key
                       :what 'path :name (or (nth (length prefix) path) (car path)) :names nil))
     (t
      (let* ((name (nth (length prefix) path))
             (names (seq-map #'cartone-name (nth 4 (cretto--term-at system prefix))))
             (guess (cartone-guess name names))
             (mended (and guess (append prefix (list guess) (nthcdr (1+ (length prefix)) path)))))
        (apply #'cartone-problem 'no-place :at prefix :key key :what 'part :name name :names names
               :guess guess
               (and mended (cretto-origin system mended port)
                    (list :fix (list 'rekey key (list mended port))))))))))

;;;; What a promise does without

(defun cretto--meant (graph origin promise)
  "The ports PROMISE, landed at ORIGIN of GRAPH, means to do without.
A name the unit does not require counts as the one its mend would write."
  (let ((requires (seq-map #'car (nth 5 (cartone-node graph (car origin))))))
    (seq-map (lambda (name) (if (memq name requires) name (or (cartone-guess name requires) name)))
             (cretto-word promise :without))))

;;;; Rings

(defun cretto--rings (edges)
  "The rings of EDGES, an alist from a vertex to those it rests on.
Each ring is a sorted list of vertices: a strong component with more than one,
or one that rests on itself."
  (let ((index 0) (stack nil) (indices (make-hash-table :test #'equal))
        (low (make-hash-table :test #'equal)) (on (make-hash-table :test #'equal)) rings)
    (cl-labels ((visit (v)
                  (puthash v index indices) (puthash v index low) (cl-incf index)
                  (push v stack) (puthash v t on)
                  (dolist (w (alist-get v edges nil nil #'equal))
                    (cond ((not (gethash w indices)) (visit w)
                           (puthash v (min (gethash v low) (gethash w low)) low))
                          ((gethash w on) (puthash v (min (gethash v low) (gethash w indices)) low))))
                  (when (= (gethash v low) (gethash v indices))
                    (let (component w)
                      (while (progn (setq w (pop stack)) (remhash w on) (push w component)
                                    (not (equal w v))))
                      (when (or (cdr component) (member v (alist-get v edges nil nil #'equal)))
                        (push (seq-sort-by #'prin1-to-string #'string< component) rings))))))
      (dolist (v (seq-map #'car edges))
        (unless (gethash v indices) (visit v))))
    (nreverse rings)))

;;;; The problems of a cretto

(defun cretto--next-bucket (p99 buckets)
  "The least of BUCKETS that is P99 or more, or nil."
  (seq-find (lambda (b) (>= b p99)) buckets))

(defun cretto--from-world-p (graph origin)
  "Whether a wire of GRAPH brings the world to ORIGIN, a unit port."
  (seq-some (lambda (edge) (and (equal (nth 1 edge) origin) (equal (car (nth 2 edge)) '(world))))
            (nth 2 graph)))

(defun cretto--measure-problems (cretto landed)
  "What is wrong with how the LANDED promises of CRETTO are measured."
  (let* ((graph (cretto-graph cretto))
         (measure (cretto-measure cretto))
         (name (cretto-measure-name measure))
         (protocols (cretto-measured measure :protocols))
         (buckets (cretto-measured measure :buckets))
         (kept (seq-filter (lambda (l) (cretto-kept-p (cdr l))) landed)))
    (append
     (seq-keep
      (pcase-lambda (`(,origin . ,promise))
        (let ((protocol (cretto-protocol graph origin)) (key (cretto-key promise))
              (p99 (cretto-word promise :p99)))
          (cond ((not (memq protocol protocols))
                 (cartone-problem 'unmeasured :at (car key) :key key :origin origin :why 'protocol
                                  :protocol protocol :measure name
                                  :fix (list 'set key :given t)))
                ((and (eq (cretto-measured measure :sees) 'world) (not (cretto--from-world-p graph origin)))
                 (cartone-problem 'unmeasured :at (car key) :key key :origin origin :why 'inside
                                  :protocol protocol :measure name
                                  :fix (list 'set key :given t)))
                ((not (memq p99 buckets))
                 (let ((next (cretto--next-bucket p99 buckets)))
                   (apply #'cartone-problem 'no-bucket :at (car key) :key key :p99 p99 :measure name
                          :near (list (car (last (seq-filter (lambda (b) (< b p99)) buckets))) next)
                          (and next (list :fix (list 'set key :p99 next)))))))))
      kept)
     (when (eq (cretto-measured measure :per) 'workload)
       (seq-keep
        (lambda (path)
          (let ((here (seq-filter (lambda (l) (and (equal (caar l) path)
                                                    (memq (cretto-protocol graph (car l)) protocols)))
                                  kept)))
            (when (cdr (seq-uniq (seq-map #'car here)))
              (cartone-problem 'one-door :at path :measure name
                               :keys (seq-map (lambda (l) (cretto-key (cdr l))) here)))))
        (seq-uniq (seq-map #'caar kept)))))))

(defun cretto--algebra-problems (cretto landed once occupied)
  "What is wrong with the promises of CRETTO, one against those it rests on.
LANDED are the well written promises where they land, ONCE those of them whose
port is promised once: only these are checked.  OCCUPIED are the ports some
promise is written for, well or not: those are not unbacked."
  (let* ((graph (cretto-graph cretto))
         (buckets (cretto-measured (cretto-measure cretto) :buckets))
         (by-origin landed)
         (rests (seq-map (pcase-lambda (`(,origin . ,promise))
                           (cons origin (cretto-rests-on graph origin (cretto--meant graph origin promise))))
                         once))
         (rings (cretto--rings (seq-map (pcase-lambda (`(,origin . ,deps))
                                          (cons origin (seq-filter (lambda (d) (assoc d by-origin)) deps)))
                                        rests)))
         (in-ring (apply #'append rings)))
    (append
     ;; The ports that promises rest on and that promise nothing: one problem each.
     (seq-keep
      (lambda (dep)
        (unless (member dep occupied)
          (cartone-problem 'unbacked :at (car dep) :port (cadr dep)
                           :protocol (cretto-protocol graph dep)
                           :resting (seq-keep (pcase-lambda (`(,origin . ,deps))
                                                (and (member dep deps)
                                                     (cretto-key (cdr (assoc origin once)))))
                                              rests))))
      (seq-uniq (seq-mapcat #'cdr rests)))
     (seq-map (lambda (ring)
                (cartone-problem 'ring :at (car (car ring)) :ports ring
                                 :keys (seq-map (lambda (o) (cretto-key (cdr (assoc o by-origin)))) ring)))
              rings)
     ;; Each promise against those it rests on, if they all promise and it is not in a ring.
     (seq-mapcat
      (pcase-lambda (`(,origin . ,deps))
        (let ((promise (cdr (assoc origin by-origin))))
          (when (and (not (member origin in-ring)) (seq-every-p (lambda (d) (assoc d by-origin)) deps) deps)
            (let* ((key (cretto-key promise))
                   (theirs (seq-map (lambda (d) (cons d (cdr (assoc d by-origin)))) deps))
                   (ok (cretto-ppm (cretto-word promise :ok)))
                   (most (cretto-series (seq-map (lambda (d) (cretto-ppm (cretto-word (cdr d) :ok))) theirs)))
                   (p99 (cretto-word promise :p99))
                   (least (apply #'+ (seq-map (lambda (d) (cretto-word (cdr d) :p99)) theirs))))
              (append
               (when (> ok most)
                 (list (cartone-problem 'too-high :at (car key) :key key :origin origin :ok ok :most most
                                        :theirs (seq-map (lambda (d) (list (car d) (cretto-ppm (cretto-word (cdr d) :ok))))
                                                         theirs)
                                        :fix (list 'set key :ok (cretto-percent most)))))
               (when (< p99 least)
                 (let ((mended (if (cretto-kept-p promise) (cretto--next-bucket least buckets) least)))
                   (list (apply #'cartone-problem 'too-fast :at (car key) :key key :origin origin :p99 p99
                                :least least
                                :theirs (seq-map (lambda (d) (list (car d) (cretto-word (cdr d) :p99))) theirs)
                                (and mended (list :fix (list 'set key :p99 mended))))))))))))
      rests))))

(defun cretto--key-p (promise)
  "Whether PROMISE has a key written as one: (PATH PORT ...)."
  (and (proper-list-p promise) (>= (length promise) 2)
       (cretto--path-p (car promise)) (symbolp (cadr promise))))

(defun cretto--place (system promise)
  "Where PROMISE counts in SYSTEM: where it lands, or where its mend would.
The unit port, or nil."
  (and (cretto--key-p promise)
       (or (cretto-origin system (car promise) (cadr promise))
           (pcase (cartone-problem-get (cretto--no-place system promise) :fix)
             (`(rekey ,_ (,path ,port)) (cretto-origin system path port))))))

(defun cretto-check (cretto)
  "The problems of CRETTO, a list; nil if its promises hold together.
The problems of its system, if any, are Cartone's, and they come alone.
One cause, one problem: a promise written in the wrong place counts where its
mend would put it, and a promise badly written still holds its place."
  (let* ((system (cretto-system cretto))
         (theirs (condition-case err (progn (cartone-graph system) nil)
                   (cartone-wrong (cadr err)))))
    (or theirs
        (let* ((measure (cretto-measure cretto))
               (name (cretto-measure-name measure))
               (measure-why (cretto--measure-form measure))
               (known (and (not measure-why) (alist-get name cretto-dialects)))
               (period-why (cretto--period-form (cretto-period cretto)))
               (graph (cretto-graph cretto))
               (placed (seq-keep (lambda (p) (let ((origin (cretto--place system p))) (and origin (cons origin p))))
                                 (cretto-promises cretto)))
               (landed (seq-remove (lambda (l) (cretto--form (cdr l))) placed))
               (once (seq-filter (lambda (l) (= 1 (seq-count (lambda (m) (equal (car m) (car l))) placed)))
                                 landed)))
          (append
           (when measure-why
             (list (cartone-problem 'not-a-measure :at (list (cartone-name system)) :measure measure
                                    :why measure-why)))
           (unless (or measure-why known)
             (let ((guess (cartone-guess name (seq-map #'car cretto-dialects))))
               (list (apply #'cartone-problem 'no-measure :at (list (cartone-name system)) :measure name
                            :guess guess (and guess (list :fix (list 'measure guess)))))))
           (when period-why
             (list (cartone-problem 'bad-period :at (list (cartone-name system))
                                    :period (cretto-period cretto) :why period-why)))
           (seq-keep (lambda (p)
                       (let ((why (cretto--form p)))
                         (and why (cartone-problem 'not-a-promise
                                                   :at (if (cretto--path-p (car-safe p)) (car p)
                                                         (list (cartone-name system)))
                                                   :promise p :why why))))
                     (cretto-promises cretto))
           (seq-keep (lambda (p)
                       (and (cretto--key-p p) (not (cretto-origin system (car p) (cadr p)))
                            (cretto--no-place system p)))
                     (cretto-promises cretto))
           ;; The ports written in :without, that the unit does not require.
           (seq-mapcat
            (pcase-lambda (`(,origin . ,promise))
              (let ((requires (seq-map #'car (nth 5 (cartone-node graph (car origin))))))
                (seq-keep (lambda (name)
                            (unless (memq name requires)
                              (let ((guess (cartone-guess name requires)))
                                (apply #'cartone-problem 'no-require :at (car promise) :key (cretto-key promise)
                                       :origin origin :name name :requires requires :guess guess
                                       (and guess (list :fix (list 'without (cretto-key promise) name guess)))))))
                          (cretto-word promise :without))))
            landed)
           (seq-keep (lambda (origin)
                       (let ((here (seq-filter (lambda (l) (equal (car l) origin)) placed)))
                         (when (cdr here)
                           (cartone-problem 'promised-twice :at (car origin) :port (cadr origin)
                                            :keys (seq-map (lambda (l) (cretto-key (cdr l))) here)))))
                     (seq-uniq (seq-map #'car placed)))
           (when known (cretto--measure-problems cretto once))
           (cretto--algebra-problems cretto landed once (seq-map #'car placed)))))))

(defun cretto-ensure (cretto)
  "Signal `cartone-wrong' with the problems of CRETTO, if there are any."
  (cartone-ensure (cretto-check cretto)))

;;;; Mending

(defun cretto-mend (cretto fix)
  "CRETTO with FIX applied.
FIX is (rekey OLD NEW), (set KEY WORD VALUE), (without KEY OLD NEW) or
\(measure NAME)."
  (pcase fix
    (`(rekey ,old ,new)
     (cretto-update cretto old (lambda (p) (append new (cddr p)))))
    (`(set ,key ,word ,value)
     (cretto-update cretto key (lambda (p) (cretto-set p word value))))
    (`(without ,key ,old ,new)
     (cretto-update cretto key
                    (lambda (p) (cretto-set p :without (seq-map (lambda (n) (if (eq n old) new n))
                                                                (cretto-word p :without))))))
    (`(measure ,name)
     ;; The dialect changes; the settings of the installation stay.
     (let ((measure (cretto-measure cretto)))
       (cretto-with-measure cretto (if (consp measure) (cons name (cdr measure)) name))))))

;;;; The texts

(defun cretto--key-text (key &optional origin)
  "KEY as words: shop/payments, port api; and where it lands, if not there."
  (concat (format "%s, port %s" (cartone-path-text (car key)) (cadr key))
          (if (and origin (not (equal origin key)))
              (format " (which is %s, port %s)" (cartone-path-text (car origin)) (cadr origin))
            "")))

(defun cretto--port-text (port)
  "PORT, (PATH PORT), as words."
  (format "%s, port %s" (cartone-path-text (car port)) (cadr port)))

(defun cretto--mend-text (fix)
  "What FIX would write, as a paragraph and the code."
  (pcase fix
    (`(rekey ,_ ,new) (list "Mended, the promise is written at:" (list 'code new)))
    (`(set ,_ ,word ,value) (list "Mended, the promise has:" (list 'code (format "%s %S" word value))))
    (`(without ,_ ,_ ,new) (list "Mended, :without names:" (list 'code new)))
    (`(measure ,name) (list "Mended, the measure is:" (list 'code name)))))

(cartone-deftext no-measure "no such measure" (at measure guess fix)
  (format "%s is measured by %s, which is not a dialect. The dialects are %s."
          (cartone-path-text at) measure (cartone--list (seq-map #'car cretto-dialects)))
  (and guess (format "Did you mean %s?" guess))
  (car (cretto--mend-text fix)) (cadr (cretto--mend-text fix)))

(cartone-deftext not-a-promise "not a promise" (at promise why)
  (format "In %s, this is not a promise:" (cartone-path-text at))
  (list 'code promise)
  why
  "For example: ((shop payments) api :ok 99.95 :p99 200).")

(cartone-deftext no-place "a promise with no place" (at key what name names guess fix)
  "This promise is written where there is nothing to promise:"
  (list 'code key)
  (pcase what
    ('port (format "%s provides no port %s. It provides %s."
                   (cartone-path-text at) name (if names (cartone--list names) "nothing")))
    ('part (format "%s has no part %s. Its parts are %s."
                   (cartone-path-text at) name (if names (cartone--list names) "none")))
    ('path (format "Below %s there is no %s: a unit has no parts." (cartone-path-text at) name)))
  (and guess (format "Did you mean %s?" guess))
  (car (cretto--mend-text fix)) (cadr (cretto--mend-text fix)))

(cartone-deftext no-require "a port the promise cannot do without" (key origin name requires guess fix)
  (format "The promise at %s does without %s, and %s requires no %s. It requires %s."
          (cretto--key-text key origin) name (cartone-path-text (car origin)) name
          (if requires (cartone--list requires) "nothing"))
  (and guess (format "Did you mean %s?" guess))
  (car (cretto--mend-text fix)) (cadr (cretto--mend-text fix)))

(cartone-deftext promised-twice "one port, promised twice" (at port keys)
  (format "%s is promised %d times, written at:" (cretto--port-text (list at port)) (length keys))
  (cons 'code keys)
  "A promise on a box is the promise of the port inside that feeds it: these are one port. Which promise is meant?")

(cartone-deftext unmeasured "a promise that cannot be seen" (key origin why protocol measure fix)
  (pcase why
    ('inside
     (format "The promise at %s is on a port only asked from inside, and %s counts only the requests that come in from the world."
             (cretto--key-text key origin) measure))
    (_
     (format "The promise at %s is on a port that speaks %s, and %s does not count its requests: %s"
             (cretto--key-text key origin) protocol measure
             (if (eq measure 'linkerd) "to Linkerd it is a stream of bytes, with no requests and no errors in it."
               "it cannot be seen."))))
  (pcase why
    ('inside "What the world is promised is read where the world comes in: the promises inside hold it up, and they count in the algebra as given. To see them, measure with a dialect that sees inside.")
    (_ "If someone else keeps it, a managed database or a vendor, it is given: it counts for who rests on it, and no alarm is made for it."))
  (car (cretto--mend-text fix)) (cadr (cretto--mend-text fix)))

(cartone-deftext not-a-measure "not a measure" (at measure why)
  (format "%s is measured by this, which is not a measure:" (cartone-path-text at))
  (list 'code measure)
  why
  (format "For example: (traefik :buckets %S)." cretto-traefik-buckets))

(cartone-deftext bad-period "a period that cannot be a budget's" (at period why)
  (format "The promises of %s have a budget over %S days." (cartone-path-text at) period)
  why)

(cartone-deftext no-bucket "a time that cannot be measured" (key p99 measure near fix)
  (format "The promise at %s answers within %s ms, and %s counts times in buckets: the nearest are %s."
          (cretto--key-text key) p99 measure
          (cartone--list (seq-map (lambda (b) (format "%s ms" b)) (remq nil near))))
  "Whether a request took less than the promise is read at the bound of a bucket. Between two bounds it cannot be said."
  (and fix "The bucket above keeps the promise honest.")
  (car (cretto--mend-text fix)) (cadr (cretto--mend-text fix)))

(cartone-deftext one-door "two promises, one count" (at measure keys)
  (format "%s has %d promises kept, and %s counts the requests of a unit together, not port by port:"
          (cartone-path-text at) (length keys) measure)
  (cons 'code keys)
  "Each promise would be read on the requests of all of them. Keep one, and let the others be given, or split the unit.")

(cartone-deftext unbacked "a promise that rests on nothing promised" (at port protocol resting)
  (format "%s (%s) promises nothing, and these promises rest on it:" (cretto--port-text (list at port)) protocol)
  (cons 'code resting)
  "A promise is at most what it rests on. Promise this port too, :given if someone else keeps it; or say, with :without, that a promise does not rest on it.")

(cartone-deftext ring "promises that rest on each other" (at keys)
  (format "These promises rest on each other, round, starting at %s:" (cartone-path-text at))
  (cons 'code keys)
  "A request that waits for a request that waits for it cannot be promised a time. Say, with :without, where the ring does not wait: a cache, a call made later.")

(cartone-deftext too-high "a promise higher than what it rests on" (key origin ok most theirs fix)
  (format "The promise at %s is %s of the requests, and it rests on:"
          (cretto--key-text key origin) (cretto-percent-text ok))
  (cons 'code (seq-map (pcase-lambda (`(,port ,ppm)) (format "%-36s %s" (cretto--port-text port) (cretto-percent-text ppm)))
                       theirs))
  (format "In series the good requests multiply: %s is the most it can promise. Lower the promise, or say, with :without, which of them it does without."
          (cretto-percent-text most))
  (car (cretto--mend-text fix)) (cadr (cretto--mend-text fix)))

(cartone-deftext too-fast "a promise quicker than what it rests on" (key origin p99 least theirs fix)
  (format "The promise at %s answers within %s ms, and it rests on:" (cretto--key-text key origin) p99)
  (cons 'code (seq-map (pcase-lambda (`(,port ,ms)) (format "%-36s %s ms" (cretto--port-text port) ms)) theirs))
  (format "Who asks them in turn waits for each: %s ms at least. Raise the promise, or say, with :without, which of them it does not wait for."
          least)
  (car (cretto--mend-text fix)) (cadr (cretto--mend-text fix)))

(provide 'cretto-check)
;;; cretto-check.el ends here
