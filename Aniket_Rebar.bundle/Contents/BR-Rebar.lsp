;; ==========================================================
;; GLOBAL HELPER: XData Attachment
;; (This only needs to appear once in the file)
;; ==========================================================
(defun BR-AttachXData (ename dia cover mark remark)
  (if (not (tblsearch "APPID" "ANIKET_REBAR")) (regapp "ANIKET_REBAR"))
  (setq xdata (list (list -3 (list "ANIKET_REBAR" 
                                   (cons 1040 dia) 
                                   (cons 1040 cover) 
                                   (cons 1000 mark) 
                                   (cons 1000 remark)))))
  (entmod (append (entget ename) xdata))
)

;; ==========================================================
;; COMMAND 1: REBAR (Draws directly on face and shrinks)
;; ==========================================================
(defun c:REBAR (/ dia cover mark p1 ent unit_factor remk rad cv_val end_param new_start new_end elist)
  (vl-load-com)
  (setq unit_factor (cond ((= (getvar "INSUNITS") 5) 0.1) ((= (getvar "INSUNITS") 6) 0.001) (t 1.0)))
  (setq dia (cond ((getreal "\nEnter Bar Diameter (mm) <16>: ")) (t 16.0)))
  (setq cover (cond ((getreal "\nEnter Concrete Cover (mm) <40>: ")) (t 40.0)))
  (setq mark (cond ((getstring t "\nEnter Bar Mark <A1>: ")) (t "A1")))
  (setq remk "Longitudinal Top Bar" rad (* dia 2.0) cv_val (* cover unit_factor))

  (if (not (tblsearch "LAYER" "RF-LREBAR")) (command "-layer" "m" "RF-LREBAR" "c" "1" "" "") (setvar "CLAYER" "RF-LREBAR"))

  (setq p1 (getpoint "\nSpecify start point of rebar: "))
  (if p1
    (progn
      (command "_.pline" p1)
      (while (= 1 (getvar "CMDACTIVE")) (command pause))
      (setq ent (entlast))
      (setq end_param (vlax-curve-getEndParam ent))
      (if (> (vlax-curve-getDistAtParam ent end_param) (* 2 cv_val))
        (progn
          (setq new_start (vlax-curve-getPointAtDist ent cv_val)
                new_end (vlax-curve-getPointAtDist ent (- (vlax-curve-getDistAtParam ent end_param) cv_val))
                elist (entget ent)
                elist (subst (cons 10 (list (car new_start) (cadr new_start))) (assoc 10 elist) elist))
          (entmod elist)
          (setq elist (reverse (entget ent))
                elist (subst (cons 10 (list (car new_end) (cadr new_end))) (assoc 10 elist) elist))
          (entmod (reverse elist))))
      (setvar "FILLETRAD" (* rad unit_factor))
      (command "_.fillet" "_p" ent)
      (command "_.pedit" ent "_w" (* dia unit_factor) "")
      (BR-AttachXData ent dia cover mark remk)
    )
  )
  (princ)
)

;; ==========================================================
;; COMMAND 2: RBOFFSET (Rebar Offset)
;; ==========================================================
(defun c:RBOFFSET (/ dia cover mark p1 ent unit_factor remk rad cv_val ins_pt red_len end_param new_start new_end elist)
  (vl-load-com)

  ;; 1. Setup Units & Defaults
  (setq unit_factor (cond 
    ((= (getvar "INSUNITS") 5) 0.1)   ; cm
    ((= (getvar "INSUNITS") 6) 0.001) ; m
    (t 1.0)                          ; mm
  ))
  
  (setq dia (cond ((getreal "\nEnter Bar Diameter (mm) <16>: ")) (t 16.0)))
  (setq cover (cond ((getreal "\nEnter Concrete Cover (mm) <40>: ")) (t 40.0)))
  (setq mark (cond ((getstring t "\nEnter Bar Mark <A1>: ")) (t "A1")))
  (setq remk "Longitudinal Bar")
  (setq rad (* dia 2.0)) 
  (setq cv_val (* cover unit_factor)) 

  ;; 2. Layer Management
  (if (not (tblsearch "LAYER" "RF-LREBAR"))
    (command "-layer" "m" "RF-LREBAR" "c" "1" "" "")
    (setvar "CLAYER" "RF-LREBAR")
  )

  ;; 3. Draw the Concrete Face (Guide Line)
  (setq p1 (getpoint "\nSpecify start point along concrete face: "))
  (if p1
    (progn
      (command "_.pline" p1)
      (while (= 1 (getvar "CMDACTIVE")) (command pause))
      (setq ent (entlast))

      ;; 4. Manual Click for Offset Direction
      (setq ins_pt (getpoint "\nClick side to Offset (Direction of cover): "))
      (if ins_pt
        (progn
          (command "_.offset" cv_val ent ins_pt "")
          (entdel ent) ;; Delete the original drawn line
          (setq ent (entlast))

          ;; 5. Reduce Length Prompt (Defaults to Yes)
          (initget "Yes No")
          (setq red_len (getkword "\nReduce length at start and end by cover? [Yes/No] <Yes>: "))
          
          ;; If user presses Enter (null) or chooses Yes
          (if (or (null red_len) (= red_len "Yes"))
            (progn
              (setq end_param (vlax-curve-getEndParam ent))
              ;; Safety check: length must be > 2x cover
              (if (> (vlax-curve-getDistAtParam ent end_param) (* 2 cv_val))
                (progn
                  (setq new_start (vlax-curve-getPointAtDist ent cv_val))
                  (setq new_end   (vlax-curve-getPointAtDist ent (- (vlax-curve-getDistAtParam ent end_param) cv_val)))

                  ;; Update Vertex Index 0 (Start)
                  (setq elist (entget ent))
                  (setq elist (subst (cons 10 (list (car new_start) (cadr new_start))) (assoc 10 elist) elist))
                  (entmod elist)

                  ;; Update Vertex Index -1 (End)
                  (setq elist (reverse (entget ent)))
                  (setq elist (subst (cons 10 (list (car new_end) (cadr new_end))) (assoc 10 elist) elist))
                  (entmod (reverse elist))
                )
                (princ "\nWarning: Bar too short to reduce length.")
              )
            )
          )

          ;; 6. Apply Final Rebar Styling
          (setvar "FILLETRAD" (* rad unit_factor))
          (command "_.fillet" "_p" ent)
          (command "_.pedit" ent "_w" (* dia unit_factor) "")

          ;; 7. Attach XData (Using your existing helper)
          (BR-AttachXData ent dia cover mark remk)
          
          (princ (strcat "\nSuccess: Bar " mark " created and offset."))
        )
        (princ "\nOffset cancelled.")
      )
    )
  )
  (princ)
)