;;; ============================================================
;;; DLPOLY (target length) & DVPOLY (segment count)
;;; - Inserts POINTs at every vertex
;;; - Creates a NEW rebuilt copy; ORIGINAL IS NOT CHANGED
;;; Requires VL (vl-load-com)
;;; ============================================================

(vl-load-com)

;;; -----------------------------
;;; Helpers
;;; -----------------------------
(defun MAI->vla (e)
  (if (and e (= (type e) 'ENAME)) (vlax-ename->vla-object e))
)

(defun MAI-CurveLen (vla)
  (vlax-curve-getDistAtParam vla (vlax-curve-getEndParam vla))
)

(defun MAI-ClosedP (vla)
  (and (vlax-property-available-p vla 'Closed)
       (= :vlax-true (vla-get-Closed vla)))
)

(defun MAI-PointAtDist (vla d)
  (vlax-curve-getPointAtParam vla (vlax-curve-getParamAtDist vla d))
)

(defun MAI-pt3->pt2 (p) (list (car p) (cadr p)))

(defun MAI-AddLWPoly (vlaLike pts2d / app doc ms sa pl coords n new)
  ;; Create new LWPolyline from 2D points, inherit basic props from vlaLike.
  (setq app (vlax-get-acad-object)
        doc (vla-get-ActiveDocument app)
        ms  (vla-get-ModelSpace doc)
        n   (length pts2d)
  )
  (if (< n 2)
    (progn (princ "\nNot enough points to create polyline.") (setq new nil))
    (progn
      (setq sa (vlax-make-safearray vlax-vbDouble (cons 0 (1- (* 2 n)))))
      (setq coords (apply 'append pts2d))
      (vlax-safearray-fill sa coords)
      (setq pl (vla-AddLightWeightPolyline ms sa))
      (if (and vlaLike (not (vlax-erased-p vlaLike)))
        (progn
          (vla-put-Layer pl (vla-get-Layer vlaLike))
          (if (vlax-property-available-p vlaLike 'Linetype)
            (vla-put-Linetype pl (vla-get-Linetype vlaLike)))
          (if (vlax-property-available-p vlaLike 'LinetypeScale)
            (vla-put-LinetypeScale pl (vla-get-LinetypeScale vlaLike)))
          (if (vlax-property-available-p vlaLike 'Color)
            (vla-put-Color pl (vla-get-Color vlaLike)))
        )
      )
      (setq new (vlax-vla-object->ename pl))
    )
  )
  new
)

(defun MAI-EnsureValidSeg (closedP nSeg)
  ;; Minimum segments needed
  (if closedP
    (max 3 nSeg)  ; closed loop needs ≥3 segments/vertices
    (max 1 nSeg)  ; open needs ≥1 segment
  )
)

;; Small helper: remove last element
(defun myButLast (lst)
  (reverse (cdr (reverse lst)))
)

;;; -----------------------------
;;; Command: DSPOLY
;;; Divide polyline using strip calculation formula
;;; Formula: (Length - (1.01 * NumStrips)) / (NumStrips - 1)
;;; Uses calculated value as target segment length (like DLPOLY)
;;; Leaves original; creates new copy + POINTs at vertices
;;; -----------------------------
(defun c:DSPOLY ( / sel e vla L numStrips d nSeg step pts3 pts2 i closedP new vlaNew)
  (prompt "\nDSPOLY – New copy using strip division formula (original unchanged).")
  (setq sel (entsel "\nSelect polyline/curve: "))
  (if (not sel) (progn (princ "\nNothing selected.") (princ))
    (progn
      (setq e   (car sel)
            vla (MAI->vla e))
      (if (not vla) (progn (princ "\nInvalid entity.") (princ))
        (progn
          (setq L (MAI-CurveLen vla))
          (if (<= L 1e-9) (progn (princ "\nCurve length is ~0.") (princ))
            (progn
              (prompt (strcat "\nTotal polyline length: " (rtos L 2 3)))
              (setq numStrips (getint "\nEnter number of strips: "))
              (if (or (null numStrips) (<= numStrips 1))
                (princ "\nNumber of strips must be greater than 1.")
                (progn
                  ;; Calculate target segment length using formula:
                  ;; d = (Length - (1.01 * NumStrips)) / (NumStrips - 1)
                  ;; Then ADD 1.01 to the result
                  (setq d (/ (- L (* 1.01 numStrips)) (- numStrips 1.0)))
                  (setq d (+ d 1.01))
                  
                  (if (<= d 0.0)
                    (princ "\nCalculated segment length is invalid (<=0). Number of strips too large for polyline length.")
                    (progn
                      (princ (strcat "\nTarget segment length (with +1.01): " (rtos d 2 3)))
                      
                      ;; NOW use the DLPOLY logic:
                      ;; Calculate number of segments = round(L/d)
                      (setq nSeg (fix (+ 0.5 (/ L d))))
                      (setq closedP (MAI-ClosedP vla))
                      (setq nSeg (MAI-EnsureValidSeg closedP nSeg))
                      
                      ;; Divide COMPLETE length by number of segments
                      (setq step (/ L nSeg))
                      
                      (princ (strcat "\nActual number of segments: " (itoa nSeg)))
                      (princ (strcat "\nActual segment length: " (rtos step 2 3)))

                      ;; Build points for new polyline
                      (setq pts3 '())
                      (if closedP
                        ;; CLOSED: nSeg vertices, last closes automatically
                        (progn
                          (setq i 0)
                          (while (< i nSeg)
                            (setq pts3 (append pts3 (list (MAI-PointAtDist vla (* i step)))))
                            (setq i (1+ i))
                          )
                        )
                        ;; OPEN: nSeg segments => nSeg+1 vertices incl. end
                        (progn
                          (setq i 0)
                          (while (<= i nSeg)
                            (setq pts3 (append pts3 (list (MAI-PointAtDist vla (* i step)))))
                            (setq i (1+ i))
                          )
                          ;; ensure exact end at L
                          (setq pts3 (append (myButLast pts3) (list (vlax-curve-getPointAtDist vla L))))
                        )
                      )

                      ;; Make new polyline (do NOT delete original)
                      (setq pts2 (mapcar 'MAI-pt3->pt2 pts3))
                      (setq new (MAI-AddLWPoly vla pts2))
                      (if new
                        (progn
                          (setq vlaNew (MAI->vla new))
                          (if closedP (vla-put-Closed vlaNew :vlax-true))
                          ;; Drop POINTs at vertices
                          (foreach p pts3 (command "_.POINT" p))
                          (princ (strcat
                            "\nCreated new polyline with "
                            (itoa nSeg) " equal segment"
                            (if (> nSeg 1) "s" "")
                            " (each ≈ " (rtos step 2 3) ")."
                            "\nBased on " (itoa numStrips) " strips input."
                            "\nOriginal unchanged."
                          ))
                        )
                        (princ "\nFailed to create new polyline.")
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  (princ)
)
;;; -----------------------------
;;; Command: DLPOLY
;;; Target segment length -> equal segments (no remainder)
;;; Leaves original; creates new copy + POINTs at vertices
;;; -----------------------------
(defun c:DLPOLY ( / sel e vla L d nSeg step pts3 pts2 i closedP new vlaNew)
  (prompt "\nDLPOLY – New copy with equal segments near a given length (original unchanged).")
  (setq sel (entsel "\nSelect polyline/curve: "))
  (if (not sel) (progn (princ "\nNothing selected.") (princ))
    (progn
      (setq e   (car sel)
            vla (MAI->vla e))
      (if (not vla) (progn (princ "\nInvalid entity.") (princ))
        (progn
          (setq L (MAI-CurveLen vla))
          (if (<= L 1e-9) (progn (princ "\nCurve length is ~0.") (princ)))
          (setq d (getreal (strcat "\nEnter target segment length (total ≈ "
                                   (rtos L 2 3) "): ")))
          (if (or (null d) (<= d 0.0))
            (princ "\nInvalid length.")
            (progn
              ;; Segments = round(L/d)
              (setq nSeg (fix (+ 0.5 (/ L d))))
              (setq closedP (MAI-ClosedP vla))
              (setq nSeg (MAI-EnsureValidSeg closedP nSeg))
              (setq step (/ L nSeg))

              ;; Build points for new polyline
              (setq pts3 '())
              (if closedP
                ;; CLOSED: nSeg vertices, last closes automatically
                (progn
                  (setq i 0)
                  (while (< i nSeg)
                    (setq pts3 (append pts3 (list (MAI-PointAtDist vla (* i step)))))
                    (setq i (1+ i))
                  )
                )
                ;; OPEN: nSeg segments => nSeg+1 vertices incl. end
                (progn
                  (setq i 0)
                  (while (<= i nSeg)
                    (setq pts3 (append pts3 (list (MAI-PointAtDist vla (* i step)))))
                    (setq i (1+ i))
                  )
                  ;; ensure exact end at L
                  (setq pts3 (append (myButLast pts3) (list (vlax-curve-getPointAtDist vla L))))
                )
              )

              ;; Make new polyline (do NOT delete original)
              (setq pts2 (mapcar 'MAI-pt3->pt2 pts3))
              (setq new (MAI-AddLWPoly vla pts2))
              (if new
                (progn
                  (setq vlaNew (MAI->vla new))
                  (if closedP (vla-put-Closed vlaNew :vlax-true))
                  ;; Drop POINTs at vertices
                  (foreach p pts3 (command "_.POINT" p))
                  (princ (strcat
                    "\nCreated new polyline with "
                    (itoa nSeg) " equal segment"
                    (if (> nSeg 1) "s" "")
                    " (each ≈ " (rtos step 2 3) "). Original unchanged."
                  ))
                )
                (princ "\nFailed to create new polyline.")
              )
            )
          )
        )
      )
    )
  )
  (princ)
)

;;; -----------------------------
;;; Command: DVPOLY
;;; Enter NUMBER OF SEGMENTS (not vertices)
;;; Leaves original; creates new copy + POINTs at vertices
;;; -----------------------------
(defun c:DVPOLY ( / sel e vla L nSeg step i pts3 pts2 closedP new vlaNew)
  (prompt "\nDVPOLY – New copy by number of segments (original unchanged).")
  (setq sel (entsel "\nSelect polyline/curve: "))
  (if (not sel) (progn (princ "\nNothing selected.") (princ))
    (progn
      (setq e   (car sel)
            vla (MAI->vla e))
      (if (not vla) (progn (princ "\nInvalid entity.") (princ))
        (progn
          (setq nSeg (getint "\nEnter number of segments (>=1; closed needs >=3): "))
          (if (or (null nSeg) (< nSeg 1))
            (princ "\nInvalid segment count.")
            (progn
              (setq closedP (MAI-ClosedP vla))
              (if (and closedP (< nSeg 3))
                (progn
                  (princ "\nClosed polyline needs at least 3 segments; using 3.")
                  (setq nSeg 3)
                )
              )

              (setq L (MAI-CurveLen vla))
              (if (<= L 1e-9) (progn (princ "\nCurve length is ~0.") (princ)))

              (setq step (/ L nSeg))
              (setq pts3 '())

              (if closedP
                ;; CLOSED: nSeg vertices
                (progn
                  (setq i 0)
                  (while (< i nSeg)
                    (setq pts3 (append pts3 (list (MAI-PointAtDist vla (* i step)))))
                    (setq i (1+ i))
                  )
                )
                ;; OPEN: nSeg segments => nSeg+1 vertices incl. end
                (progn
                  (setq i 0)
                  (while (<= i nSeg)
                    (setq pts3 (append pts3 (list (MAI-PointAtDist vla (* i step)))))
                    (setq i (1+ i))
                  )
                  ;; ensure exact end at L
                  (setq pts3 (append (myButLast pts3) (list (vlax-curve-getPointAtDist vla L))))
                )
              )

              ;; Make new polyline (do NOT delete original)
              (setq pts2 (mapcar 'MAI-pt3->pt2 pts3))
              (setq new (MAI-AddLWPoly vla pts2))
              (if new
                (progn
                  (setq vlaNew (MAI->vla new))
                  (if closedP (vla-put-Closed vlaNew :vlax-true))
                  ;; Drop POINTs at vertices
                  (foreach p pts3 (command "_.POINT" p))
                  (princ (strcat
                    "\nCreated new polyline with "
                    (itoa nSeg) " segment"
                    (if (> nSeg 1) "s" "")
                    (if closedP
                      (strcat " (" (itoa nSeg) " vertices, closed).")
                      (strcat " (" (itoa (1+ nSeg)) " vertices, open).")
                    )
                    " Original unchanged."
                  ))
                )
                (princ "\nFailed to create new polyline.")
              )
            )
          )
        )
      )
    )
  )
  (princ)
)

;;; -----------------------------
;;; Optional: make points visible
;;; ; (setvar 'PDMODE 3)
;;; ; (setvar 'PDSIZE 1.5)
;;; -----------------------------
