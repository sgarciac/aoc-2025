(load "../matrix-stuff.lisp")

(read-map "example")

(defun original-beams (splitters)
  (loop for col from 0 below (cols splitters)
        while (not (char= #\S (val splitters (make-pos  0 col))))
        finally (return (list col))))

(defun split (splitters row beams)
  (when (>= row (rows splitters))
    (return-from split))
  (remove-duplicates
   (loop for beam in beams
         appending (if (char= #\^ (val splitters (make-pos row beam)))
                       (remove-if (lambda (col) (or (< col 0) (>= col (cols splitters))))
                                  (list (1- beam) (1+ beam)))
                       (list beam)))))


(defun count-splits (splitters row beams)
  (when (or  (>= row (rows splitters))
             (< row 0))
    (return-from count-splits 0))
  (loop for beam in beams
        counting (char= #\^ (val splitters (make-pos row beam)))))

;; part 1
(loop
  with splitters = (read-map "input")
  for row from 0 below (rows splitters)
  for prev-beams = (original-beams splitters) then beams
  for beams = (original-beams splitters) then (split splitters row beams)
  summing (count-splits splitters row prev-beams))

;; part 2
;; beams contain: (pos . count-of-timeslines-that-get-you-here)
(defun find-mergeables (beams)
  (loop for beam1 in beams do
    (loop for beam2 in beams do
      (when (and
             (not (eq beam1 beam2))
             (= (car beam1) (car beam2)))
        (return-from find-mergeables (list beam1 beam2))))))

(defun merge-splits (ibeams)
  (loop
    for beams = ibeams then (cons
                             (cons (car (first mergeables)) (+ (cdr (first mergeables)) (cdr (second mergeables)) ))
                             (remove-if (lambda (m) (find m mergeables)) beams))
    for mergeables = (find-mergeables beams) then (find-mergeables beams)

    while mergeables
    finally (return beams)))

(defun split-count-timelines (splitters row beams)
  (when (>= row (rows splitters))
    (return-from split))
  (merge-splits
   (loop for beam in beams
         appending (if (char= #\^ (val splitters (make-pos row (car beam))))
                       (mapcar
                        (lambda (c) (cons c (cdr beam)))
                        (remove-if (lambda (col) (or (< col 0) (>= col (cols splitters))))
                                   (list (1- (car beam)) (1+ (car beam)))))
                       (list beam)))))

(defun original-beams2 (splitters)
  (loop for col from 0 below (cols splitters)
        while (not (char= #\S (val splitters (make-pos  0 col))))
        finally (return (list (cons col 1)))))

(time
 (loop
   with splitters = (read-map "input")
   for row from 0 below (rows splitters)
   for prev-beams = (original-beams2 splitters) then beams
   for beams = (original-beams2 splitters) then (split-count-timelines splitters row beams)
   finally (return (loop for beam in beams summing (cdr beam)))))
