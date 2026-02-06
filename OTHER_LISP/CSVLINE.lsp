(defun c:CSVPOLY (/ file line data count numcols pairs i j ptlist)
  (setq file (getfiled "Select CSV File" "" "csv" 8))
  
  (if file
    (progn
      (setq f (open file "r"))
      
      ;; Skip header line
      (read-line f)
      
      (setq count 0)
      
      ;; Read each row
      (while (setq line (read-line f))
        (setq data (parseCSVLine line))
        
        ;; Calculate number of coordinate pairs (skip first column POINT)
        (setq numcols (- (length data) 1))
        (setq pairs (/ numcols 2))
        
        ;; Build list of points for this row
        (if (>= pairs 2)
          (progn
            (setq ptlist '())
            (setq i 0)
            
            ;; Collect all coordinate pairs
            (while (< i pairs)
              (setq j (* i 2))
              (setq x (atof (nth (+ j 1) data)))
              (setq y (atof (nth (+ j 2) data)))
              (setq ptlist (append ptlist (list (list x y))))
              (setq i (+ i 1))
            )
            
            ;; Draw polyline through all points
            (if (> (length ptlist) 1)
              (progn
                (command "_.PLINE")
                (setq k 0)
                (while (< k (length ptlist))
                  (command (nth k ptlist))
                  (setq k (+ k 1))
                )
                (command "")
                (setq count (+ count 1))
              )
            )
          )
        )
      )
      (close f)
      
      (princ (strcat "\nDrawn " (itoa count) " polylines on current layer."))
    )
    (princ "\nNo file selected.")
  )
  (princ)
)

;; Helper function to parse CSV line
(defun parseCSVLine (line / result item start pos)
  (setq result '())
  (setq start 0)
  (while (setq pos (vl-string-position 44 line start)) ; 44 = comma
    (setq item (substr line (+ start 1) (- pos start)))
    (setq result (append result (list item)))
    (setq start (+ pos 1))
  )
  (setq result (append result (list (substr line (+ start 1)))))
  result
)

(princ "\nType CSVPOLY to run. Creates one polyline per row connecting all coordinate pairs.")
(princ)