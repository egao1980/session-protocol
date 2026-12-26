;;;; SESSION-HANDLER and requests from another origin (#9): the session cookie is
;;;; SameSite=Lax, which does not separate ports or sibling subdomains.

(in-package #:session-protocol/middleware/tests)

(defun page-env (browser &key (method :post) fetch-site origin (host "localhost:8080"))
  "A request a page makes with BROWSER's cookies."
  (let* ((env (make-env :cookie (browser-cookie-header browser) :method method))
         (headers (getf env :headers)))
    (loop for (name value) in (list (list "sec-fetch-site" fetch-site) (list "origin" origin)
                                    (list "host" host))
          when value do (setf (gethash name headers) value))
    env))

(deftest-parametrize requests-from-another-origin
    ((method fetch-site origin host allowed)
     :ids ("other-port" "other-port-no-fetch-metadata" "cross-site" "rebound-get" "rebound-post"
           "own-page" "own-page-no-fetch-metadata" "no-browser" "link-from-another-site")
     (:post "same-site" "http://localhost:3000" "localhost:8080" nil)
     (:post nil "http://localhost:3000" "localhost:8080" nil)
     (:post "cross-site" "https://evil.example" "localhost:8080" nil)
     (:get nil nil "attacker.example:8080" nil)
     (:post nil "http://attacker.example:8080" "attacker.example:8080" nil)
     (:post "same-origin" "http://localhost:8080" "localhost:8080" t)
     (:post nil "http://localhost:8080" "localhost:8080" t)
     (:post nil nil "localhost:8080" t)
     (:get "cross-site" nil "localhost:8080" t))
  (with-world ()
    (let* ((app (visitor-app))
           (browser (started app "k" 1))
           (calls (calls *cache*))
           (*visit* (counter "k"))
           (*visit-value* nil)
           (response (funcall app (page-env browser :method method :fetch-site fetch-site
                                                    :origin origin :host host))))
      (ok (= (if allowed 200 403) (first response)))
      (ok (equal (and allowed 2) *visit-value*) "the app runs only for an allowed request")
      (unless allowed
        (ok (equal calls (calls *cache*)) "no store call")
        (ok (null (set-cookies response)) "no Set-Cookie")))))

(deftest session-handler-takes-the-cross-origin-options
  (with-world ()
    (flet ((status (initargs &rest keys)
             (first (funcall (visitor-app :initargs initargs)
                             (apply #'page-env (make-browser) keys)))))
      (ok (= 200 (status '(:cross-origin-trusted-origins ("http://localhost:3000"))
                         :fetch-site "same-site" :origin "http://localhost:3000")))
      (ok (= 200 (status '(:cross-origin-allowed-hosts ("app.example"))
                         :method :get :host "app.example")))
      (ok (signals (status '(:cross-origin-trusted-origins "http://localhost:3000")) 'type-error)))))
