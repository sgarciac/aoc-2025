(ql:quickload "heap")
(defvar *distances*)

(defstruct point x y z)

(defun distance (p1 p2)
  (sqrt (+ (expt (- (point-x p1) (point-x p2)) 2)
           (expt (- (point-y p1) (point-y p2)) 2)
           (expt (- (point-z p1) (point-z p2)) 2))))

(defun parse-point (string)
  (let ((parts (mapcar #'parse-integer (cl-ppcre:split "," string))))
    (make-point :x (first parts) :y (second parts) :z (third parts))))

(defun read-junctions (file)
  (with-open-file (s file)
    (loop for line = (read-line s nil) while line collecting (parse-point line) into numbers
          finally (return (coerce numbers '(vector point))))))

(defvar *close-junctions*)
(defvar *junctions*)
(defvar *circuits*)
(defvar *distances*)

(defun init (file)
  (setf *junctions* (read-junctions file))
  (setf *circuits* (make-array (list (length *junctions*))))
  (setf *distances* (make-array (list (length *junctions*) (length *junctions*))))
  (setf *close-junctions*
        (heap:make-heap #'< :key
                        (lambda (pair)
                          (aref *distances* (car pair) (cdr pair)))))

  (loop for i from 0 below (length *junctions*) do
    (setf (aref *circuits* i) i))
  (loop for i from 0 below (length *junctions*) do
    (loop for j from i below (length *junctions*) do
      (progn
        (setf (aref *distances* i j) (distance (aref *junctions* i) (aref *junctions* j)))
        (when (not (= i j)) (heap:heap-push (cons i j) *close-junctions*))))))

(defun part1 (file runs n)
  (init file)
  (dotimes (i runs)
    (let* ((pair (heap:heap-pop *close-junctions*))
           (circuit (min (aref *circuits*  (car pair)) (aref *circuits* (cdr pair))))
           (replaced-circuit (max (aref *circuits*  (car pair)) (aref *circuits* (cdr pair)))))
      (loop for i from 0 below (length *circuits*)
            do (when (= (aref *circuits* i) replaced-circuit)
                 (setf (aref *circuits* i) circuit)))))
  (apply #'*
         (subseq
          (loop with counters = (make-hash-table :test #'eq)
                for circuit across *circuits*
                do (progn
                     (when (not (gethash circuit counters))
                       (setf (gethash circuit counters) 0))
                     (incf (gethash circuit counters)))
                finally (return
                          (sort (loop for c being the hash-values in counters collecting c)
                                #'>
                                )))
          0 n)))

(part1 "input" 1000 3)

(defun all-equal (vector)
  (loop for i from 1 below (length vector)
        do (when (not (= (aref vector 0) (aref vector i)))
             (return-from all-equal nil)))
  t)


(defun part2 (file)
  (init file)
  (loop
    for prev-pair = nil then pair
    for pair = (heap:heap-pop *close-junctions*) then (heap:heap-pop *close-junctions*)
    while (not (all-equal *circuits*))
    do (let* ((circuit (min (aref *circuits*  (car pair)) (aref *circuits* (cdr pair))))
              (replaced-circuit (max (aref *circuits*  (car pair)) (aref *circuits* (cdr pair)))))
         (loop for i from 0 below (length *circuits*)
               do (when (= (aref *circuits* i) replaced-circuit)
                    (setf (aref *circuits* i) circuit))))
    finally (return (* (point-x (aref *junctions* (car prev-pair)))
                       (point-x (aref *junctions* (cdr prev-pair)))))))

(part2 "input")
