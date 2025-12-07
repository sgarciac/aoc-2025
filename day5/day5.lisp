(ql:quickload "cl-ppcre")

(defvar *ranges* '())
(defvar *entries* '())
(defun read-input (file)
  (setf *ranges* '())
  (setf *entries* '())
  (with-open-file (s file)
    (loop for line = (read-line s nil) while line
          do
             (let ((parts (mapcar #'parse-integer (cl-ppcre:split "-" line))))
               (cond ((= 2 (length parts))
                      (push (cons (first  parts) (second parts)) *ranges*))
                     ((= 1 (length parts))
                      (push (car parts) *entries*)))))))

(defun entry-in-range-p (entry range)
  (and (>= entry (car range)) (<= entry (cdr range))))

(defun valid-entry-p (entry ranges)
  (find-if (lambda (range) (entry-in-range-p entry range))
           ranges))

;; part 1
(read-input "input")
(loop for entry in *entries* counting (valid-entry-p entry *ranges*))

;; part 2
(defun overlap-p (range1 range2)
  (or (entry-in-range-p (car range1) range2)
      (entry-in-range-p (cdr range1) range2)
      (entry-in-range-p (cdr range2) range1)
      (entry-in-range-p (cdr range2) range1)))

;; assumes ranges overlap
(defun merge-ranges (range1 range2)
  (cons (min (car range1) (cdr range1) (car range2) (cdr range2))
        (max (car range1) (cdr range1) (car range2) (cdr range2))))

(defun find-overlap (ranges)
  (loop for r1 in ranges do
    (loop for r2 in ranges
          when (not (eq r1 r2))
            do (when (overlap-p r1 r2)
                 (return-from find-overlap (cons r1 r2))))))

(defun merge-all-ranges (ranges-to-merge)
  (loop
    with ranges = ranges-to-merge
    for pair = (find-overlap ranges) then (find-overlap ranges)
    while pair
    do (let ((merged (merge-ranges (car pair) (cdr pair))))
         (setf ranges
               (cons merged
                     (loop for range in ranges
                           when (not (or (eq range (car pair))
                                         (eq range (cdr pair))))
                             collecting range))))
    finally (return ranges)))

(defun range-length (range)
  (1+ (- (max (car range) (cdr range))
         (min (car range) (cdr range)))))

(defun part2 ()
  (loop for range in (merge-all-ranges *ranges*)
        summing (range-length range)))

(read-input "input")
(part2)
