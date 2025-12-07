;; (defmacro macro-alias (to macro)
;;   `(setf (macro-function ',to) (macro-function ',macro)))
;; (macro-alias mvb multiple-value-bind)

(load "matrix-stuff.lisp")
(defconstant +empty+ #\.)
(defconstant +paper+ #\@)
(defun paper-p (map pos) (char= (val map pos) +paper+))

(defun accessible-paper-p (map pos)
  (and (paper-p map pos)
       (< (loop for candidate in (adjs map pos)
                counting (paper-p map candidate)) 4)))

(defun lift (map)
  (loop
    with removed = 0
    for row from 0 below (rows map) do
      (loop for col from 0 below (cols map) do
        (let ((p (make-pos row col)))
          (when (accessible-paper-p map p)
            (incf removed)
            (setval map p #\.))))
    finally (return removed)))

;; part 1
(loop
  with map = (read-map "input")
  for row from 0 below (rows map)
  summing
  (loop for col from 0 below (cols map)
        counting (accessible-paper-p map (make-pos row col))))

;; part 2
(time  (loop
         with map = (read-map "input")
         for  removed = (lift map) then (lift map)
         while (not (zerop removed))
         summing removed))
