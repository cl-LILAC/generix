;;;; Pure policy shared by the desktop and the isolated worker.
(defpackage #:generix.relay.policy
  (:use #:cl)
  (:export #:private-address-p #:safe-url-p #:safe-name-p #:safe-string-p))
(in-package #:generix.relay.policy)

(defun private-address-p (s)
  "Accept literal private, carrier-grade NAT and loopback IPv4 addresses."
  (when (and (stringp s) (<= 7 (length s) 15) (= 3 (count #\. s)))
    (let ((octets
            (loop for start = 0 then (1+ end)
                  for end = (position #\. s :start start)
                  for part = (subseq s start end)
                  unless (and (<= 1 (length part) 3)
                              (or (= 1 (length part)) (char/= (char part 0) #\0))
                              (every (lambda (c) (char<= #\0 c #\9)) part)
                              (<= (parse-integer part) 255))
                    do (return-from private-address-p nil)
                  collect (parse-integer part) while end)))
      (destructuring-bind (a b c d) octets
        (declare (ignore c))
        (and (/= d 255)
             (or (member a '(10 127)) (and (= a 192) (= b 168))
                 (and (= a 100) (<= 64 b 127)) (and (= a 172) (<= 16 b 31))))))))

(defun safe-string-p (s max)
  "Check display text length, excluding controls and directional overrides."
  (and (stringp s) (<= 1 (length s) max)
       (loop for c across s for n = (char-code c)
             never (or (< n 32) (<= 127 n 159) (<= #x202a n #x202e) (<= #x2066 n #x2069)))))

(defun safe-url-p (s)
  "Permit only explicit web URLs without embedded user information."
  (and (safe-string-p s 4096) (not (find #\\ s)) (not (find #\Space s))
       (let* ((start (cond ((eql 0 (search "https://" s)) 8) ((eql 0 (search "http://" s)) 7)))
              (end (and start (or (position-if (lambda (c) (find c "/?#")) s :start start)
                                  (length s)))))
         (and start (< start end) (not (position #\@ s :start start :end end))))))

(defun safe-name-p (s)
  "Accept a single visible leaf without separators, traversal or wildcard syntax."
  (and (safe-string-p s 100) (not (find (char s 0) ". -"))
       (not (find (char s (1- (length s))) ". "))
       (not (find-if (lambda (c) (find c "/\\:*?[]<>|")) s))))
