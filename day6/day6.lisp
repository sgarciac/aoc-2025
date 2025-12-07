(ql:quickload "cl-ppcre")

(defun read-input (file)
  (let* ((lines (with-open-file (s file)
                  (loop for line = (read-line s nil) while line collect line)))
         (numbers (loop for line in (reverse (cdr (reverse lines)))
                        collect (mapcar #'parse-integer
                                        (remove "" (cl-ppcre:split " +" line) :test #'string=))))
         (rows (length numbers))
         (cols (length (first numbers)))
         (m (make-array (list rows cols)))
         (operations
           (remove "" (cl-ppcre:split " +" (car (last lines))) :test #'string=))
         )
    (loop for row in numbers
          for  r from 0 below rows
          do (loop for c from 0 below cols
                   do (setf (aref m r c) (nth c row))))
    (cons  m operations)))

(defun operation (c)
  (if (string= c "*") #'* #'+))

(defun rows (m) (array-dimension m 0))
(defun cols (m) (array-dimension m 1))
(defun val (m row col) (aref m row col))

(defun part1 (file)
  (let* ((input (read-input file))
         (operands (car input))
         (operations (cdr input)))
    (loop for col from 0 below (cols operands)
          summing
          (reduce (operation (nth col operations))
                  (loop for row from 0 below (rows operands)
                        collecting (val operands row col))))))

(part1 "input")

;; part 2
(defun read-map (file)
  (let* ((lines (with-open-file (s file)
                  (loop for line = (read-line s nil) while line collect line)))
         (rows (1- (length lines)))
         (cols (apply #'max (mapcar #'length lines)))
         (operations
           (remove "" (cl-ppcre:split " +" (car (last lines))) :test #'string=))
         (m (make-array (list rows cols))))
    (loop for line in (reverse (cdr (reverse lines)))
          for  row from 0 below rows
          do (loop for col from 0 below cols do (setf (aref m row col)
                                                      (if (>= col (length line))
                                                          #\Space
                                                          (aref line col)))))
    (cons m operations)))

(defun rotate-right (m)
  (let ((nm (make-array (list (cols m) (rows m)))))
    (loop for r from 0 below (rows m) do
      (loop for c from 0 below (cols m) do
        (setf (aref nm c r) (aref m r c))))
    nm))


(let* ((input (read-map "input"))
       (m (car input))
       (operations (cdr input))
       (nm (rotate-right m))
       (nstrings (loop for r from 0 below (rows nm)
                       collecting
                       (loop for c from 0 below (cols nm)
                             collecting (aref nm r c) into chars
                             finally (return (string-trim '(#\Space) (coerce chars 'string))))))
       (groups (loop
                 with bags = '()
                 with bag = '()
                 for token in nstrings
                 do (if (string= "" token)
                        (progn  (push bag bags) (setf bag '()))
                        (push (parse-integer token) bag))
                 finally (progn (push bag bags) (return (reverse  bags))))))
  (loop for bag in groups
        for col = 0 then (+ 1 col)
        summing
        (reduce (operation (nth col operations)) bag)))
