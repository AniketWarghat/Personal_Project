(defun c:EPOINT (/ ss i ent entType points)
  (setq ss (ssget)) ; Get a selection set from the user
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)) ; Get the entity from the selection set
        (setq entType (cdr (assoc 0 (entget ent)))) ; Get the entity type

        ; Initialize the list of points to place points at
        (setq points '())

        ; Check the type of the object and extract relevant points
        (cond
          ; If the object is a line, get its endpoints
          ((= entType "LINE")
           (setq points (list (cdr (assoc 10 (entget ent))) ; Start point
                              (cdr (assoc 11 (entget ent))))) ; End point
          )

          ; If the object is a polyline, get all vertices
          ((or (= entType "LWPOLYLINE") (= entType "POLYLINE"))
           (setq points (mapcar 'cdr (vl-remove-if-not 
                                        '(lambda (x) (= (car x) 10)) 
                                        (entget ent))))
          )

          ; If the object is a circle, get its center
          ((= entType "CIRCLE")
           (setq points (list (cdr (assoc 10 (entget ent)))))
          )

          ; Add other object types and their key points here...

        ) ; End cond

        ; Place points at the identified locations
        (foreach pt points
          (command "POINT" pt)
        )

        ; Move to the next entity
        (setq i (1+ i))
      )
    )
  )
  (princ)
)
