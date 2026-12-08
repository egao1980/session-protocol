(in-package #:session-protocol/tests)

;;; 0.2.2: the load verdict and the commit effects are logic-protocol rule
;;; programs (#2). The 0.2.1 COND forms are kept here as the oracle.

(defun %old-load-verdict (&key same-id idle-over absolute-over)
  (cond ((not same-id) :drop)
        ((or idle-over absolute-over) :expire)
        (t :keep)))

(defun %old-commit-effects (&key loaded ended expired rotated changed moved stale empty)
  (cond ((or ended expired)
         (append (and expired (not ended) (list :end))
                 (and loaded (list :delete-loaded))
                 (list :expire-cookie)))
        ((if loaded (or rotated changed moved stale) (not empty))
         (append (and loaded rotated (list :delete-loaded))
                 (list :save :cookie)))
        (t '())))

(defun %flag-sets (n)
  "Every list of N booleans."
  (if (zerop n)
      (list '())
      (loop for rest in (%flag-sets (1- n))
            append (list (cons nil rest) (cons t rest)))))

(deftest load-verdict-rules-match-the-old-cond
  (let ((mismatches '()))
    (dolist (flags (%flag-sets 3))
      (let ((args (mapcan #'list '(:same-id :idle-over :absolute-over) flags)))
        (unless (eq (apply #'%old-load-verdict args)
                    (apply #'stack-session::%load-verdict args))
          (push args mismatches))))
    (ok (null mismatches) (format nil "mismatches: ~s" mismatches))))

(deftest commit-effect-rules-match-the-old-cond
  (let ((mismatches '()) (cases 0))
    (dolist (flags (%flag-sets 8))
      (incf cases)
      (let ((args (mapcan #'list '(:loaded :ended :expired :rotated :changed
                                   :moved :stale :empty)
                          flags)))
        (unless (equal (apply #'%old-commit-effects args)
                       (apply #'stack-session::%commit-effects args))
          (push args mismatches))))
    (ok (= 256 cases))
    (ok (null mismatches) (format nil "mismatches: ~s" mismatches))))

(deftest decisions-explain-themselves
  (multiple-value-bind (verdict proof)
      (stack-session::%load-verdict :same-id t :idle-over t)
    (ok (eq :expire verdict))
    (ok (typep proof 'stack-logic:proof))
    (ok (member '(stack-session::idle-over) (stack-logic:proof-base-facts proof)
                :test #'equal)
        "expired because idle"))
  (multiple-value-bind (effects proofs)
      (stack-session::%commit-effects :loaded t :rotated t)
    (ok (equal '(:delete-loaded :save :cookie) effects))
    (let ((delete (cdr (assoc :delete-loaded proofs))))
      (ok (typep delete 'stack-logic:proof))
      (ok (member '(stack-session::rotated) (stack-logic:proof-base-facts delete)
                  :test #'equal)
          "the loaded id is deleted because the id rotated"))))
