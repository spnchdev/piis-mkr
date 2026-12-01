(deftemplate dataset-info
   (slot id (type SYMBOL))
   (slot filename (type STRING))
   (slot label (type STRING))
   (slot loaded (type SYMBOL) (allowed-values TRUE FALSE) (default FALSE)))

(deftemplate point
   (slot dataset (type SYMBOL))
   (slot x (type NUMBER))
   (slot y (type NUMBER)))

(deftemplate query-x
   (slot dataset (type SYMBOL))
   (slot x (type NUMBER)))

(deftemplate linear-model
   (slot dataset (type SYMBOL))
   (slot b0 (type NUMBER))
   (slot b1 (type NUMBER))
   (slot r2 (type NUMBER))
   (slot mse (type NUMBER))
   (slot rmse (type NUMBER)))

(deffacts initial-config
   (dataset-info (id main) (filename "data.txt") (label "Dataset from data.txt") (loaded FALSE))
   (query-x (dataset main) (x 6))
   (query-x (dataset main) (x 10)))

(defrule load-data-from-file
   (declare (salience 20))
   ?info <- (dataset-info (id ?ds) (filename ?file) (loaded FALSE))
   =>
   (if (not (open ?file data-in "r")) then
      (printout t "Error: Could not open data file " ?file crlf)
    else
      (bind ?line (readline data-in))
      (while (neq ?line EOF) do
         (if (and (> (str-length ?line) 0)
                  (neq (sub-string 1 1 ?line) "#")) then
            (bind ?tokens (explode$ ?line))
            (if (>= (length$ ?tokens) 2) then
               (bind ?x (nth$ 1 ?tokens))
               (bind ?y (nth$ 2 ?tokens))
               (if (and (numberp ?x) (numberp ?y)) then
                  (assert (point (dataset ?ds) (x ?x) (y ?y))))))
         (bind ?line (readline data-in)))
      (close data-in))
   (modify ?info (loaded TRUE)))

(defrule fit-simple-linear-regression
   (declare (salience 10))
   (dataset-info (id ?ds) (label ?label) (loaded TRUE))
   (not (linear-model (dataset ?ds)))
   =>
   (bind ?n 0)
   (bind ?sum-x 0.0)
   (bind ?sum-y 0.0)
   (do-for-all-facts ((?p point)) (eq ?p:dataset ?ds)
      (bind ?n (+ ?n 1))
      (bind ?sum-x (+ ?sum-x ?p:x))
      (bind ?sum-y (+ ?sum-y ?p:y)))

   (if (< ?n 2) then
      (printout t "=== " ?label " ===" crlf)
      (printout t "Error: At least two data points are required, got " ?n crlf crlf)
    else
      (bind ?mean-x (/ ?sum-x ?n))
      (bind ?mean-y (/ ?sum-y ?n))
      (bind ?sxx 0.0)
      (bind ?syy 0.0)
      (bind ?sxy 0.0)
      (do-for-all-facts ((?p point)) (eq ?p:dataset ?ds)
         (bind ?dx (- ?p:x ?mean-x))
         (bind ?dy (- ?p:y ?mean-y))
         (bind ?sxx (+ ?sxx (* ?dx ?dx)))
         (bind ?syy (+ ?syy (* ?dy ?dy)))
         (bind ?sxy (+ ?sxy (* ?dx ?dy))))

      (if (< (abs ?sxx) 1.0e-12) then
         (printout t "=== " ?label " ===" crlf)
         (printout t "Error: Zero variance in x (all x values are identical)." crlf crlf)
       else
         (bind ?b1 (/ ?sxy ?sxx))
         (bind ?b0 (- ?mean-y (* ?b1 ?mean-x)))
         (bind ?sse 0.0)
         (do-for-all-facts ((?p point)) (eq ?p:dataset ?ds)
            (bind ?yhat (+ ?b0 (* ?b1 ?p:x)))
            (bind ?err (- ?p:y ?yhat))
            (bind ?sse (+ ?sse (* ?err ?err))))
         (bind ?mse (/ ?sse ?n))
         (bind ?rmse (sqrt ?mse))
         (if (< (abs ?syy) 1.0e-12) then
            (bind ?r2 1.0)
          else
            (bind ?r2 (- 1.0 (/ ?sse ?syy))))
         (assert (linear-model
                    (dataset ?ds)
                    (b0 ?b0)
                    (b1 ?b1)
                    (r2 ?r2)
                    (mse ?mse)
                    (rmse ?rmse))))))

(defrule report-linear-model
   (declare (salience 5))
   (dataset-info (id ?ds) (label ?label))
   (linear-model (dataset ?ds) (b0 ?b0) (b1 ?b1) (r2 ?r2) (mse ?mse) (rmse ?rmse))
   =>
   (printout t "=== " ?label " ===" crlf)
   (printout t "Data points: ")
   (do-for-all-facts ((?p point)) (eq ?p:dataset ?ds)
      (printout t "(" ?p:x ", " ?p:y ") "))
   (printout t crlf)
   (format t "Equation:    y = %.4f + %.4f * x%n" ?b0 ?b1)
   (format t "R^2:         %.6f%n" ?r2)
   (format t "MSE:         %.6f%n" ?mse)
   (format t "RMSE:        %.6f%n" ?rmse)
   (do-for-all-facts ((?q query-x)) (eq ?q:dataset ?ds)
      (bind ?pred (+ ?b0 (* ?b1 ?q:x)))
      (format t "Predict(x=%g) = %.4f%n" ?q:x ?pred))
   (printout t crlf))
