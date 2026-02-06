(defun get-polyline-points-from-dxf (ename / dxf-data pts code val)
  "Extract polyline/lwpolyline vertices from DXF data (AutoCAD LT compatible)"
  
  (setq dxf-data (entget ename))
  (setq pts '())
  
  ;; DXF code 10 = vertex coordinates (x, y, z)
  ;; For 2D polylines, we only use x and y
  (foreach item dxf-data
    (setq code (car item))
    (setq val (cdr item))
    
    (if (= code 10)
      (setq pts (append pts (list (list (car val) (cadr val)))))
    )
  )
  
  pts
)

(defun get-spline-points-from-dxf (ename / dxf-data pts pt-list code val)
  "Extract spline control points from DXF data (AutoCAD LT compatible)"
  
  (setq dxf-data (entget ename))
  (setq pts '())
  
  ;; DXF code 11 = spline control points (x, y, z)
  ;; For 2D splines, we only use x and y
  (foreach item dxf-data
    (setq code (car item))
    (setq val (cdr item))
    
    (if (= code 11)
      (setq pts (append pts (list (list (car val) (cadr val)))))
    )
  )
  
  (if (null pts)
    (progn
      (princ "\nWarning: No control points found, trying fit points...")
      ;; Try DXF code 1 for fit points as fallback
      (foreach item dxf-data
        (setq code (car item))
        (setq val (cdr item))
        (if (= code 1)
          (setq pts (append pts (list (list (car val) (cadr val)))))
        )
      )
    )
  )
  
  pts
)

(defun analyze-curve-curvature (entity-name / pts i p1 p2 p3 dx1 dy1 dx2 dy2 cross sign prev-sign segments curr-segment)
  "Analyzes curve and separates by curvature direction (normal pointing up vs down)"
  
  ;; Get points from spline, polyline, or lwpolyline
  (setq pts (get-curve-points entity-name))
  (if (or (null pts) (< (length pts) 3))
    (progn
      (princ "\nError: Need at least 3 points to analyze curvature")
      (princ (strcat "\nPoints found: " (if pts (itoa (length pts)) "0")))
      nil
    )
  )
  
  ;; Initialize
  (setq i 0)
  (setq prev-sign 0)
  (setq segments '())
  (setq curr-segment (list (nth 0 pts)))
  
  ;; Analyze each point
  (while (< i (- (length pts) 2))
    (setq p1 (nth i pts))
    (setq p2 (nth (+ i 1) pts))
    (setq p3 (nth (+ i 2) pts))
    
    ;; Calculate vectors
    (setq dx1 (- (car p2) (car p1)))
    (setq dy1 (- (cadr p2) (cadr p1)))
    (setq dx2 (- (car p3) (car p2)))
    (setq dy2 (- (cadr p3) (cadr p2)))
    
    ;; Cross product (determines curvature direction)
    ;; Positive = left turn (normal points up/inside)
    ;; Negative = right turn (normal points down/outside)
    (setq cross (- (* dx1 dy2) (* dy1 dx2)))
    
    ;; Determine sign
    (if (> (abs cross) 0.0001)
      (setq sign (if (> cross 0) 1 -1))
      (setq sign 0) ;; Straight
    )
    
    ;; Check for direction change
    (if (and (not (zerop sign)) (not (zerop prev-sign)) (/= sign prev-sign))
      (progn
        ;; Direction changed - save current segment and start new one
        (setq segments (append segments (list curr-segment)))
        (setq curr-segment (list p2))
      )
    )
    
    ;; Add point to current segment
    (setq curr-segment (append curr-segment (list p2)))
    
    ;; Update previous sign
    (if (not (zerop sign))
      (setq prev-sign sign)
    )
    
    (setq i (+ i 1))
  )
  
  ;; Add final point
  (setq curr-segment (append curr-segment (list (last pts))))
  (setq segments (append segments (list curr-segment)))
  
  ;; Output results
  (print-segments segments)
  (create-segment-copies entity-name segments)
  (break-curve-at-segments entity-name segments)
  
  segments
)

(defun get-curve-points (ename / obj type pts i pt dxf-type)
  "Extract points from spline, polyline, or lwpolyline"
  
  (setq obj (vlax-ename->vla-object ename))
  (setq type (vlax-get obj 'ObjectName))
  (setq dxf-type (cdr (assoc 0 (entget ename))))
  
  (princ (strcat "\nDetected type: " type " (DXF: " dxf-type ")"))
  
  (cond
    ((or (= type "AcDbSpline") (= dxf-type "SPLINE"))
     ;; For AutoCAD LT compatibility - read spline points from DXF
     (get-spline-points-from-dxf ename)
    )
    
    ((or (= type "AcDb2dPolyline") (= dxf-type "POLYLINE"))
     (setq pts '())
     (vlax-for vert obj
       (if (= (vlax-get vert 'ObjectName) "AcDbVertex")
         (setq pts (append pts (list (list (vlax-get vert 'x) (vlax-get vert 'y)))))
       )
     )
     pts
    )
    
    ((or (= type "AcDbLWPolyline") (= type "AcDbPolyline") (= dxf-type "LWPOLYLINE"))
     ;; For AutoCAD LT compatibility - read from DXF
     (get-polyline-points-from-dxf ename)
    )
    
    (t
     (princ (strcat "\nUnsupported curve type: " type " / " dxf-type))
     nil
    )
  )
)

(defun break-curve-at-segments (orig-ename segments / i seg ent modelspace)
  "Break the original curve at segment boundaries"
  
  (setq modelspace (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object))))
  (setq i 0)
  
  ;; Delete original curve
  (vla-delete (vlax-ename->vla-object orig-ename))
  
  ;; Create separate polylines for each segment
  (foreach seg segments
    (create-polyline-from-points seg modelspace i)
    (setq i (+ i 1))
  )
  
  (princ (strcat "\n\nBroke curve into " (itoa (length segments)) " separate segments"))
  (princ "\nOriginal curve deleted - segments are now separate objects")
)

(defun create-segment-copies (orig-ename segments / modelspace i)
  "Create copies of the original curve as separate segments with color coding"
  
  (setq modelspace (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object))))
  (setq i 0)
  
  (foreach seg segments
    (create-polyline-from-points seg modelspace i)
    (setq i (+ i 1))
  )
  
  (princ (strcat "\nCreated " (itoa (length segments)) " segment copies in drawing"))
)

(defun create-polyline-from-points (pts modelspace seg-num / pline pt-array i)
  "Create a lwpolyline from point list"
  
  ;; Create point array
  (setq pt-array (vlax-make-safearray vlax-vbDouble (cons 0 (- (* (length pts) 2) 1))))
  (setq i 0)
  
  (foreach pt pts
    (vlax-safearray-put-element pt-array i (car pt))
    (vlax-safearray-put-element pt-array (+ i 1) (cadr pt))
    (setq i (+ i 2))
  )
  
  ;; Create polyline
  (setq pline (vla-AddLightWeightPolyline modelspace pt-array))
  
  ;; Set color based on segment number (alternating colors)
  (vlax-put pline 'color (+ 2 (mod seg-num 6)))
  
  ;; Set line weight
  (vlax-put pline 'lineweight acLnWt025mm)
  
  ;; Set layer name
  (vlax-put pline 'layer (strcat "Segment_" (itoa (+ seg-num 1))))
  
  pline
)

(defun print-segments (segments / i j)
  "Display segment information"
  
  (princ "\n\n=== CURVE SEGMENTATION RESULTS ===\n")
  (princ (strcat "Total segments: " (itoa (length segments)) "\n\n"))
  
  (setq i 0)
  (foreach seg segments
    (princ (strcat "Segment " (itoa (+ i 1)) ": "))
    (princ (strcat (itoa (length seg)) " points\n"))
    
    (setq j 0)
    (foreach pt seg
      (if (< j 3)
        (princ (strcat "  Pt" (itoa j) ": (" (rtos (car pt) 2 4) ", " (rtos (cadr pt) 2 4) ")\n"))
      )
      (if (= j 3)
        (princ "  ...\n")
      )
      (setq j (+ j 1))
    )
    (princ "\n")
    (setq i (+ i 1))
  )
)

;; COMMAND TO RUN
(defun c:curveseg ( / ename)
  "Command: Select a curve to segment by curvature direction"
  (princ "\nSelect curve (spline, polyline, or lwpolyline): ")
  (setq ename (car (entsel)))
  
  (if ename
    (analyze-curve-curvature ename)
    (princ "\nNo selection")
  )
  (princ)
)

(princ "\nLoaded: Type CURVESEG to analyze curve curvature direction")