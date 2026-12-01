(defstruct linear-model
  b0
  b1
  r2
  mse
  rmse)

(defun mean (values)
  "Compute the arithmetic mean of a non-empty list of numbers."
  (when (null values)
    (error "Cannot compute mean of an empty list."))
  (/ (reduce #'+ values) (float (length values) 1.0d0)))

(defun fit-linear-regression (points)
  "Fit simple linear regression y = b0 + b1 * x to a list of (x . y) pairs."
  (let ((n (length points)))
    (when (< n 2)
      (error "At least two data points are required, got ~D." n))
    (let* ((xs (mapcar #'car points))
           (ys (mapcar #'cdr points))
           (mean-x (mean xs))
           (mean-y (mean ys))
           (sxx (reduce #'+ (mapcar (lambda (x) (expt (- x mean-x) 2)) xs)))
           (syy (reduce #'+ (mapcar (lambda (y) (expt (- y mean-y) 2)) ys)))
           (sxy (reduce #'+ (mapcar (lambda (x y) (* (- x mean-x) (- y mean-y))) xs ys))))
      (when (< (abs sxx) 1.0d-12)
        (error "Zero variance in x: all x values are identical."))
      (let* ((b1 (/ sxy sxx))
             (b0 (- mean-y (* b1 mean-x)))
             (sse (reduce #'+ (mapcar (lambda (pt)
                                        (let ((err (- (cdr pt) (+ b0 (* b1 (car pt))))))
                                          (* err err)))
                                      points)))
             (mse (/ sse (float n 1.0d0)))
             (rmse (sqrt mse))
             (r2 (if (< (abs syy) 1.0d-12)
                     1.0d0
                     (- 1.0d0 (/ sse syy)))))
        (make-linear-model :b0 b0 :b1 b1 :r2 r2 :mse mse :rmse rmse)))))

(defun predict (model x)
  "Predict y for a given x using a fitted linear-model."
  (+ (linear-model-b0 model)
     (* (linear-model-b1 model) x)))

(defun load-points (filepath)
  "Load (x . y) pairs from FILEPATH, ignoring blank lines and # comments."
  (with-open-file (in filepath :direction :input)
    (loop for line = (read-line in nil nil)
          while line
          for trimmed = (string-trim '(#\Space #\Tab #\Return) line)
          when (and (> (length trimmed) 0)
                    (char/= (char trimmed 0) #\#))
          collect (let ((*read-eval* nil))
                    (with-input-from-string (s trimmed)
                      (let ((x (read s nil nil))
                            (y (read s nil nil)))
                        (unless (and (numberp x) (numberp y))
                          (error "Invalid data line in ~A: ~S" filepath line))
                        (cons (float x 1.0d0) (float y 1.0d0))))))))

(defun run-test (name points test-xs)
  "Fit model on POINTS, print summary metrics, and evaluate TEST-XS."
  (format t "=== ~A ===~%" name)
  (format t "Data points: ~A~%" points)
  (let ((model (fit-linear-regression points)))
    (format t "Equation:    y = ~,4F + ~,4F * x~%"
            (linear-model-b0 model)
            (linear-model-b1 model))
    (format t "R^2:         ~,6F~%" (linear-model-r2 model))
    (format t "MSE:         ~,6F~%" (linear-model-mse model))
    (format t "RMSE:        ~,6F~%" (linear-model-rmse model))
    (dolist (x test-xs)
      (format t "Predict(x=~A) = ~,4F~%" x (predict model x)))
    (terpri)))

(defun main ()
  (let* ((args (cdr sb-ext:*posix-argv*))
         (filepath (if args (first args) "data.txt"))
         (points (load-points filepath)))
    (run-test (format nil "Dataset from ~A" filepath) points '(6 10))))

(main)
