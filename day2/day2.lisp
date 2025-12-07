(ql:quickload "cl-ppcre")
(use-package 'cl-ppcre)

(defvar *input* "269351-363914,180-254,79-106,771-1061,4780775-4976839,7568-10237,33329-46781,127083410-127183480,19624-26384,9393862801-9393974421,2144-3002,922397-1093053,39-55,2173488366-2173540399,879765-909760,85099621-85259580,2-16,796214-878478,163241-234234,93853262-94049189,416472-519164,77197-98043,17-27,88534636-88694588,57-76,193139610-193243344,53458904-53583295,4674629752-4674660925,4423378-4482184,570401-735018,280-392,4545446473-4545461510,462-664,5092-7032,26156828-26366132,10296-12941,61640-74898,7171671518-7171766360,3433355031-3433496616
")

(defvar *input-example* "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124")

(defun parse-input (input)
  (mapcar (lambda (part)
            (let ((ends (split "-" part)))
              (cons (parse-integer (car ends))
                    (parse-integer (cadr ends)))))
          (split "," input)))

(defun count-digits (n)
  (length (write-to-string n)))

(defun replicate (val n)
  (parse-integer
   (format nil "~{~A~}" (make-list n :initial-element val))))

(defun is-in (val ranges)
  (find-if (lambda (range) (and (>= val (car range)) (<= val (cdr range)))) ranges))

(defun solution (input maxreps)
  (loop
    with ranges = (parse-input input)
    for n in (remove-duplicates
              (loop
                for i from 1 to 99999
                append
                (loop for j from 2 to (min maxreps (ceiling (/ 10 (count-digits i))))
                      when (is-in (replicate i j) ranges)
                        collect (replicate i j))))
    sum n))

(time  (solution *input* 2))
(time  (solution *input* 10))


(ceiling  (/ 10 (count-digits 9999)))
