(ql:quickload "cl-ppcre")

(defun read-input (file)
  (with-open-file (s file)
    (loop for line = (read-line s nil) while line
          for parts = (cl-ppcre:split "," line)
          collecting (cons (parse-integer (first parts)) (parse-integer (second parts)))
          )))
;;; area
(defun area (p1 p2)
  (* (1+ (abs (- (car p1) (car p2)))) (1+ (abs (- (cdr p1) (cdr p2))))))

(area (cons 2 5) (cons 11 1))
;;; part1
(loop
  with points = (read-input "input")
  for point in points
  maximizing
  (loop for point2 in points
        maximizing (area point point2)))

;;; part 2
(defun make-colors () (make-hash-table :test #'equal))
(defun get-color (point colors) (gethash point colors))
(defun has-color (point colors) (get-color point colors))
(defun greenp (point colors) (eq (gethash point colors) :green))
(defun redp (point colors) (eq (gethash point colors) :red))
(defun make-red (point colors) (setf (gethash point colors) :red))
(defun make-green (point colors) (setf (gethash point colors) :green))
(defun do-step (point step)
  (cons (+ (car point) (car step))
        (+ (cdr point) (cdr step))))

(defun find-step (from to)
  (if  (= (car from) (car to))
       (if (> (cdr from) (cdr to))
           (cons 0 -1)
           (cons 0 1))
       (if (> (car from) (car to))
           (cons -1 0)
           (cons 1 0))))

(defun top-left (points)
  (loop for point in points
        minimizing (car point) into xmin
        minimizing (cdr point) into ymin
        finally (return (cons xmin ymin))))

(defun bottom-right (points)
  (loop for point in points
        maximizing (car point) into xmax
        maximizing (cdr point) into ymax
        finally (return (cons xmax ymax))))

(defun init-colors-border (points)
  (loop
    with colors = (make-colors)
    for origin in points
    for destination in (rest points)
    for step = (find-step origin destination)
    do (loop for p = origin then (do-step p step)
             while (not (equal p destination))
             do (if (equal p origin)
                    (make-red p colors)
                    (make-green p colors)))
    finally (let* ((origin destination)
                   (destination (first points))
                   (step (find-step origin destination)))
              (loop for p = origin then (do-step p step)
                    while (not (equal p destination))
                    do (if (equal p origin)
                           (make-red p colors)
                           (make-green p colors)))
              (return colors))))

(defun inside-p (point points borders)
  (when (has-color point borders)
    (return-from inside-p t))
  (loop with ranges = (loop for p in points
                            for p2 in (rest points)
                            collecting (cons p p2) into rs
                            finally (return (cons (cons p2 (first points)) rs)))
        for range in ranges
        counting (and
                  (> (cdr point) (min (cdr (car range)) (cdr (cdr range))))
                  (<= (cdr point) (max (cdr (car range)) (cdr (cdr range))))
                  (<= (car point) (max (car (car range)) (car (cdr range))))
                  (not (eq (cdr (car range)) (cdr (cdr range))))
                  (let ((xinters
                          (+
                           (/
                            (*
                             (- (cdr point) (cdr (car range)))
                             (- (car (cdr range)) (car (car range))))
                            (- (cdr (cdr range)) (cdr (car range)))
                            )
                           (car (car range)))))
                    (or (<= (car point) xinters)
                        (= (car (car range)) (car (cdr range))))))   into crossings
        finally (return (oddp crossings))))


(defun all-inside (borders points tl br memo)
  (labels ((memoed-inside-p (col row)
             (if (nth-value 1 (gethash (cons col row) memo))
                 (gethash (cons col row) memo)
                 (let ((ip (inside-p (cons col row) points borders)))
                   (setf (gethash (cons col row) memo)
                         ip
                         )
                   ip
                   ))))
    (loop for col from (car tl) upto (car br) do
      (when (not (memoed-inside-p col (cdr tl)))
        (return-from all-inside nil)))
    (loop for col from (car tl) upto (car br) do
      (when (not (memoed-inside-p col (cdr br)))
        (return-from all-inside nil)))
    (loop for row from (cdr tl) upto (cdr br) do
      (when (not (memoed-inside-p (car tl) row))
        (return-from all-inside nil)))
    (loop for row from (cdr tl) upto (cdr br) do
      (when (not (memoed-inside-p (car br) row))
        (return-from all-inside nil)))
    t))

;; part 2
(loop
  with memo = (make-hash-table :test #'equal)
  with points = (read-input "example")
  with borders = (init-colors-border points)
  with maxarea = 0
  for point in points
  do
     (progn (print point)
            (loop for point2 in points
                  do
                     (let* ((pairs (list point point2))
                            (tl (top-left pairs))
                            (br (bottom-right pairs)))

                       (when (and (> (area tl br) maxarea)
                                  (all-inside borders points tl br memo))
                         (setf maxarea (area tl br))))))
  finally (return maxarea))

(area (cons 98292 50082) (cons 97437 57349))
