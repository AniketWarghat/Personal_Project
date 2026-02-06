(defun c:POTOCSV ( / ss ent num filename file obj coords)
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
          (setq coords (vlax-get obj 'Coordinates))
        )

        ;; Handle LWPOLYLINE objects by getting the start point
        (if (eq (vla-get-ObjectName obj) "AcDbPolyline")
          (setq coords (vlax-curve-getPointAtParam ent 0.0))
        )

        ;; Write the coordinates to the file, ensuring all three XYZ components are present
        (write-line (strcat (rtos (car coords) 2 4) "," (rtos (cadr coords) 2 4) "," (rtos (caddr coords) 2 4)) file)
      )

      ;; Close the file
      (close file)
      (princ (strcat "\nXYZ coordinates exported to " filename))
    )
    (princ "\nNo objects selected.")
  )
  (princ)
)
