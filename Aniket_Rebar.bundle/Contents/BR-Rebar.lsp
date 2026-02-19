;;; ===========================================================================
;;; BR-REBAR SYSTEM - METERS OFFSET & SCALED WIDTH
;;; ===========================================================================

(regapp "REBAR_DATA")

;;; --- 1. CREATION COMMAND ---
(defun c:BR (/ ename dia cover barmark spacing drawWidth m_rad offDist sidePt)
  ;; Collect Inputs in mm as requested in your previous logic 
  (setq dia (getreal "\nDiameter (mm) <16>: ")
        dia (if dia dia 16.0)
        cover (getreal "\nCover (mm) <40>: ")
        cover (if cover cover 40.0)
        barmark (getstring T "\nBar Mark <A1>: ")
        barmark (if (= barmark "") "A1" barmark)
        spacing (getint "\nSpacing (mm) <200>: ")
        spacing (if spacing spacing 200))

  ;; METERS CONVERSIONS 
  (setq drawWidth (/ dia 1000.0))                     ; Width in m
  (setq m_rad (/ (* dia 2.0) 1000.0))                 ; Mandrel Radius in m
  (setq offDist (/ (+ cover (/ dia 2.0)) 1000.0))     ; OFFSET IN METERS

  (setvar "FILLETRAD" m_rad)
  (setvar "PLINETYPE" 2)

  (princ (strcat "\nDraw along concrete face (Offset will be " (rtos offDist 2 4) "m):"))
  (command "_.pline")
  (while (> (getvar "CMDACTIVE") 0) (command pause))
  
  (setq ename (entlast))
  
  (if ename
    (progn
      (setq sidePt (getpoint "\nClick on the SIDE to offset the bar towards: "))
      
      ;; 1. OFFSET IN METERS 
      (command "_.offset" offDist ename sidePt "")
      
      ;; 2. Cleanup original trace line
      (entdel ename)
      (setq ename (entlast))

      ;; 3. Apply Mandrel Fillets
      (command "_.fillet" "_P" ename)
      
      ;; 4. Apply Scaled Width (m)
      (command "_.pedit" ename "_W" drawWidth "_X")
      
      ;; 5. Attach XDATA
      (BR-UpdateXdata ename dia cover barmark spacing)
      
      (princ (strcat "\nRebar " barmark " created with " (rtos offDist 2 4) "m offset."))
    )
  )
  (princ)
)

;;; --- 2. EDIT COMMAND ---
;;; --- 2. UPDATED EDIT COMMAND WITH FALLBACK ---
(defun c:BREDIT (/ ss ename xdata dia cover barmark spacing)
  ;; Check for an existing selection (from the double-click)
  (setq ss (ssget "_I")) 
  (if (null ss) (setq ss (ssget ":S:E" '((0 . "LWPOLYLINE")))))
  
  (if ss
    (progn
      (setq ename (ssname ss 0)
            xdata (assoc -3 (entget ename '("REBAR_DATA"))))
      
      ;; 1. Check if it is a REBAR object
      (if xdata
        (progn
          (setq xdata (cdadr xdata)
                dia     (cdr (assoc 1040 xdata))
                cover   (cdr (assoc 1040 (cdr (member (assoc 1040 xdata) xdata))))
                barmark (cdr (assoc 1000 (cdr (member (assoc 1000 xdata) xdata))))
                spacing (cdr (assoc 1070 xdata)))
          (BR-OpenEditDialog ename dia cover barmark spacing)
        )
        ;; 2. If NO XData found, treat as a NORMAL POLYLINE
        (progn
          (princ "\nObject is not Rebar. Launching PEDIT...")
          (command "_.pedit" ename)
        )
      )
    )
  )
  (princ)
)

;;; --- 3. DIALOG HANDLER ---
(defun BR-OpenEditDialog (ename dia cover barmark spacing / dcl_id result old_tag)
  (setq old_tag (strcat barmark " (%%c" (rtos dia 2 0) ")"))
  (setq dcl_id (load_dialog "BR-Rebar.dcl"))
  (if (not (new_dialog "bredit_dialog" dcl_id)) (exit))
  
  (set_tile "dia" (rtos dia 2 0))
  (set_tile "cover" (rtos cover 2 0))
  (set_tile "barmark" barmark)
  (set_tile "spacing" (itoa spacing))
  (set_tile "updatetag" "1")

  (action_tile "accept" 
    "(setq n_dia (atof (get_tile \"dia\")) n_cov (atof (get_tile \"cover\")) n_mar (get_tile \"barmark\") n_spa (atoi (get_tile \"spacing\")) do_tag (get_tile \"updatetag\")) (done_dialog 1)")

  (if (= (start_dialog) 1)
    (progn
      (BR-UpdateXdata ename n_dia n_cov n_mar n_spa)
      ;; Update width in meters
      (command "_.pedit" ename "_W" (/ n_dia 1000.0) "_X")
      (if (= do_tag "1")
        (BR-UpdateAssociatedTag old_tag (strcat n_mar " (%%c" (rtos n_dia 2 0) ")")))
    )
  )
  (unload_dialog dcl_id)
)

;;; --- 4. HELPERS ---
(defun BR-UpdateXdata (ename dia cover barmark spacing)
  (entmod (append (vl-remove-if '(lambda (x) (= -3 (car x))) (entget ename))
    (list (list -3 (list "REBAR_DATA" (cons 1000 "REBAR_OBJ") (cons 1040 dia) (cons 1040 cover) (cons 1000 barmark) (cons 1070 spacing))))))
)

(defun BR-UpdateAssociatedTag (oldStr newStr / ss i m m_data)
  (setq ss (ssget "_X" '((0 . "MULTILEADER"))))
  (if ss
    (repeat (setq i (sslength ss))
      (setq m (ssname ss (setq i (1- i)))
            m_data (entget m))
      (if (vl-string-search oldStr (cdr (assoc 304 m_data)))
        (entmod (subst (cons 304 newStr) (assoc 304 m_data) m_data)))
    )
  )
)

(defun c:BRTAG (/ ss ename xdata dia barmark pt1 tagStr)
  (setq ss (ssget ":S:E" '((0 . "LWPOLYLINE"))))
  (if ss
    (progn
      (setq ename (ssname ss 0)
            xdata (cdadr (assoc -3 (entget ename '("REBAR_DATA")))))
      (if xdata
        (progn
          (setq dia (cdr (assoc 1040 xdata))
                barmark (cdr (assoc 1000 (cdr (member (assoc 1000 xdata) xdata))))
                tagStr (strcat barmark " (%%c" (rtos dia 2 0) ")"))
          (setq pt1 (getpoint "\nArrowhead location: "))
          (command "_.mleader" pt1 pause tagStr)
        )
      )
    )
  )
  (princ)
)