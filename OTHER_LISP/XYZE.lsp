(defun c:XYZE ( / ss ent num filename file obj coords i numVertices)
  ;; Prompt user for selection of points or polylines
  (setq ss (ssget '((0 . "POINT,LWPOLYLINE")))) ;; Modify to select other objects if needed
  ;; If selection set is not empty
  (if ss
    (progn
      ;; Prompt user for the filename and path
      (setq filename (getfiled "Save XYZ to Excel" "C:\\output.csv" "csv" 1))
      ;; Open the file for writing with overwrite permission
      (setq file (open filename "w"))
      ;; Write header to CSV file
      (write-line "X,Y,Z" file)
      ;; Loop through the selected objects and write coordinates to the file
      (repeat (setq num (sslength ss))
        (setq ent (ssname ss (setq num (1- num))))
        (setq obj (vlax-ename->vla-object ent))
        ;; Handle POINT objects
        (if (eq (vla-get-ObjectName obj) "AcDbPoint")
          (progn
            (setq coords (vlax-get obj 'Coordinates))
            ;; Write the coordinates to the file
            (write-line (strcat (rtos (car coords) 2 4) "," (rtos (cadr coords) 2 4) "," (rtos (caddr coords) 2 4)) file)
          )
        )
        ;; Handle LWPOLYLINE objects by getting ALL vertices
        (if (eq (vla-get-ObjectName obj) "AcDbPolyline")
          (progn
            ;; Get the number of vertices in the polyline
            (setq numVertices (fix (vlax-curve-getEndParam ent)))
            ;; Loop through each vertex
            (setq i 0)
            (while (<= i numVertices)
              (setq coords (vlax-curve-getPointAtParam ent (float i)))
              ;; Write the coordinates to the file
              (write-line (strcat (rtos (car coords) 2 4) "," (rtos (cadr coords) 2 4) "," (rtos (caddr coords) 2 4)) file)
              (setq i (1+ i))
            )
          )
        )
      )
      ;; Close the file
      (close file)
      (princ (strcat "\nXYZ coordinates exported to " filename))
    )
    (princ "\nNo objects selected.")
  )
  (princ)
)