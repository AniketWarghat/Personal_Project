;; ==========================================================
;; BR-REBAR.LSP
;; Rebar Detailing Plugin for AutoCAD LT 2026
;; Author  : AniketWarghat
;; Standard: IS 456 : 2000 + IS 2502
;; Version : 1.4.0
;;
;; v1.4 NEW: RBEDIT auto-updates fillet/mandrel radius
;;           when diameter is changed, per IS 456 table:
;;           dia <= 20mm → internal bend radius = 2 x dia
;;           dia >  20mm → internal bend radius = 3 x dia
;; ==========================================================


;; ==========================================================
;; HELPER 1: Get ALL vertices of a LWPOLYLINE as list
;; Returns: ( (x0 y0) (x1 y1) ... )
;; ==========================================================
(defun BR-GetVertices (ename / elist verts grp)
  (setq elist (entget ename) verts '())
  (foreach grp elist
    (if (= (car grp) 10)
      (setq verts (append verts (list (list (cadr grp) (caddr grp)))))
    )
  )
  verts
)


;; ==========================================================
;; HELPER 2: Unit vector from pt A to pt B (2D)
;; ==========================================================
(defun BR-UnitVec (pa pb / dx dy len)
  (setq dx  (- (car pb)  (car pa))
        dy  (- (cadr pb) (cadr pa))
        len (sqrt (+ (* dx dx) (* dy dy))))
  (if (> len 0.001)
    (list (/ dx len) (/ dy len))
    (list 1.0 0.0)
  )
)


;; ==========================================================
;; HELPER 3: Set first vertex (index 0) of polyline
;; ==========================================================
(defun BR-SetStartVertex (ename newpt / el)
  (setq el (entget ename))
  (entmod (subst
    (cons 10 (list (car newpt) (cadr newpt)))
    (assoc 10 el)
    el))
)


;; ==========================================================
;; HELPER 4: Set last vertex (index -1) of polyline
;; ==========================================================
(defun BR-SetEndVertex (ename newpt / el)
  (setq el (reverse (entget ename)))
  (entmod (reverse (subst
    (cons 10 (list (car newpt) (cadr newpt)))
    (assoc 10 el)
    el)))
)


;; ==========================================================
;; HELPER 5: Unit factor for drawing units
;; ==========================================================
(defun BR-UnitFactor ()
  (cond
    ((= (getvar "INSUNITS") 5) 0.1)    ; cm
    ((= (getvar "INSUNITS") 6) 0.001)  ; m
    (t 1.0)                            ; mm (default)
  )
)


;; ==========================================================
;; HELPER 6: IS 456 Mandrel / Fillet Radius Calculator
;;
;; IS 456:2000 Clause 26.2.2 + IS 2502 — Fe500:
;;   Bar dia <= 20mm : minimum internal bend radius = 2 x dia
;;   Bar dia >  20mm : minimum internal bend radius = 3 x dia
;;
;; AutoCAD FILLET uses the internal bend radius directly.
;; Returns the fillet radius in drawing units (scaled by uf)
;; ==========================================================
(defun BR-MandrelRadius (dia uf)
  (setq multiplier (if (<= dia 20.0) 2.0 3.0))
  (* dia multiplier uf)
)


;; ==========================================================
;; HELPER 7: Apply mandrel (re-fillet all bends at new radius)
;; This re-runs fillet on the polyline with the new radius
;; so all corners update when diameter changes in RBEDIT
;; ==========================================================
(defun BR-ApplyMandrel (ename n_dia uf / frad)
  (setq frad (BR-MandrelRadius n_dia uf))
  (setvar "FILLETRAD" frad)
  (command "_.fillet" "_p" ename)
  (princ (strcat
    "\nMandrel updated — IS 456 radius: "
    (rtos (* frad (/ 1.0 uf)) 2 1) "mm"
    " (multiplier: " (if (<= n_dia 20.0) "2x" "3x") " dia)"))
)


;; ==========================================================
;; HELPER 8: Attach XData with original face points
;; ==========================================================
(defun BR-AttachXData (ename dia cover mark remark orig-start orig-end)
  (if (not (tblsearch "APPID" "ANIKET_REBAR")) (regapp "ANIKET_REBAR"))
  (entmod
    (append (entget ename)
      (list (list -3
        (list "ANIKET_REBAR"
          (cons 1040 dia)
          (cons 1040 cover)
          (cons 1000 mark)
          (cons 1000 remark)
          (cons 1010 (list (car orig-start) (cadr orig-start) 0.0))
          (cons 1010 (list (car orig-end)   (cadr orig-end)   0.0))
        )))))
)


;; ==========================================================
;; HELPER 9: Update XData — preserves original face points
;; ==========================================================
(defun BR-UpdateXdata (ename n_dia n_cov n_mar / xd orig_s orig_e)
  (setq xd     (cdadr (assoc -3 (entget ename '("ANIKET_REBAR"))))
        orig_s (cdr (nth 4 xd))
        orig_e (cdr (nth 5 xd)))
  (entmod
    (append
      (vl-remove-if '(lambda (x) (= -3 (car x))) (entget ename))
      (list (list -3
        (list "ANIKET_REBAR"
          (cons 1040 n_dia)
          (cons 1040 n_cov)
          (cons 1000 n_mar)
          (cons 1000 "Edited")
          (cons 1010 orig_s)
          (cons 1010 orig_e)
        )))))
)


;; ==========================================================
;; HELPER 10: Apply cover from original stored face points
;; Each end moves along its OWN leg axis — no diagonal offset
;; ==========================================================
(defun BR-ApplyCoverFromOrigin (ename n_cov / xd
                                              orig_s orig_e
                                              verts v1 vpen
                                              uf cv
                                              uvs uve
                                              new_s new_e)
  (setq uf  (BR-UnitFactor)
        cv  (* n_cov uf))

  (setq xd     (cdadr (assoc -3 (entget ename '("ANIKET_REBAR"))))
        orig_s (cdr (nth 4 xd))
        orig_e (cdr (nth 5 xd)))

  (setq orig_s (list (car orig_s) (cadr orig_s))
        orig_e (list (car orig_e) (cadr orig_e)))

  (setq verts (BR-GetVertices ename)
        v1    (cadr verts)
        vpen  (nth (- (length verts) 2) verts))

  (setq uvs (BR-UnitVec orig_s v1)
        uve (BR-UnitVec orig_e vpen))

  (setq new_s (list (+ (car orig_s)  (* cv (car uvs)))
                    (+ (cadr orig_s) (* cv (cadr uvs))))
        new_e (list (+ (car orig_e)  (* cv (car uve)))
                    (+ (cadr orig_e) (* cv (cadr uve)))))

  (BR-SetStartVertex ename new_s)
  (BR-SetEndVertex   ename new_e)

  (princ (strcat
    "\nVertex 0  → (" (rtos (car new_s) 2 1) ", " (rtos (cadr new_s) 2 1) ")"
    "\nVertex -1 → (" (rtos (car new_e) 2 1) ", " (rtos (cadr new_e) 2 1) ")"
    "\nCover: " (rtos n_cov 2 0) "mm from original concrete face"))
)


;; ==========================================================
;; COMMAND 1: REBAR
;; Draw pline on face → shorten by cover → apply mandrel
;; ==========================================================
(defun c:REBAR (/ dia cover mark remk rad uf cv
                   p1 ent verts orig_s orig_e
                   v1 vpen uvs uve new_s new_e)
  (vl-load-com)
  (setq uf (BR-UnitFactor))

  (setq dia   (cond ((getreal "\nEnter Bar Diameter (mm) <16>: ")) (t 16.0))
        cover (cond ((getreal "\nEnter Concrete Cover (mm) <40>: ")) (t 40.0))
        mark  (cond ((getstring t "\nEnter Bar Mark <A1>: ")) (t "A1"))
        remk  "Longitudinal Bar"
        cv    (* cover uf))

  (if (not (tblsearch "LAYER" "RF-LREBAR"))
    (command "-layer" "m" "RF-LREBAR" "c" "4" "" "")
    (setvar "CLAYER" "RF-LREBAR"))

  (setq p1 (getpoint "\nSpecify start point of rebar: "))
  (if p1
    (progn
      (command "_.pline" p1)
      (while (= 1 (getvar "CMDACTIVE")) (command pause))
      (setq ent (entlast))

      ;; Capture original face points BEFORE shortening
      (setq verts  (BR-GetVertices ent)
            orig_s (car verts)
            orig_e (last verts)
            v1     (cadr verts)
            vpen   (nth (- (length verts) 2) verts))

      ;; Apply IS 456 mandrel radius and bar width
      (setvar "FILLETRAD" (BR-MandrelRadius dia uf))
      (command "_.fillet" "_p" ent)
      (command "_.pedit" ent "_w" (* dia uf) "")

      ;; Store xdata with original face points
      (BR-AttachXData ent dia cover mark remk orig_s orig_e)

      (princ (strcat
        "\nBar " mark " placed."
        " | Dia: " (rtos dia 2 0) "mm"
        " | Cover: " (rtos cover 2 0) "mm"
        " | Mandrel: " (rtos (BR-MandrelRadius dia 1.0) 2 0) "mm radius"))
    )
  )
  (princ)
)


;; ==========================================================
;; COMMAND 2: RBOFFSET
;; ==========================================================
(defun c:RBOFFSET (/ dia cover mark remk uf cv
                      p1 ent ins_pt red_len
                      verts orig_s orig_e v1 vpen
                      uvs uve new_s new_e)
  (vl-load-com)
  (setq uf (BR-UnitFactor))

  (setq dia   (cond ((getreal "\nEnter Bar Diameter (mm) <16>: ")) (t 16.0))
        cover (cond ((getreal "\nEnter Concrete Cover (mm) <40>: ")) (t 40.0))
        mark  (cond ((getstring t "\nEnter Bar Mark <A1>: ")) (t "A1"))
        remk  "Longitudinal Bar"
        cv    (* cover uf))

  (if (not (tblsearch "LAYER" "RF-LREBAR"))
    (command "-layer" "m" "RF-LREBAR" "c" "4" "" "")
    (setvar "CLAYER" "RF-LREBAR"))

  (setq p1 (getpoint "\nSpecify start point along concrete face: "))
  (if p1
    (progn
      (command "_.pline" p1)
      (while (= 1 (getvar "CMDACTIVE")) (command pause))
      (setq ent (entlast))

      (setq ins_pt (getpoint "\nClick side to offset (direction of cover): "))
      (if ins_pt
        (progn
          (command "_.offset" cv ent ins_pt "")
          (entdel ent)
          (setq ent (entlast))

          (setq verts  (BR-GetVertices ent)
                orig_s (car verts)
                orig_e (last verts)
                v1     (cadr verts)
                vpen   (nth (- (length verts) 2) verts))

          (initget "Yes No")
          (setq red_len (getkword "\nReduce length at start and end by cover? [Yes/No] <Yes>: "))

          (if (or (null red_len) (= red_len "Yes"))
            (progn
              (setq uvs (BR-UnitVec orig_s v1)
                    uve (BR-UnitVec orig_e vpen))
              (setq new_s (list (+ (car orig_s)  (* cv (car uvs)))
                                (+ (cadr orig_s) (* cv (cadr uvs))))
                    new_e (list (+ (car orig_e)  (* cv (car uve)))
                                (+ (cadr orig_e) (* cv (cadr uve)))))
              (BR-SetStartVertex ent new_s)
              (BR-SetEndVertex   ent new_e)
            )
          )

          (setvar "FILLETRAD" (BR-MandrelRadius dia uf))
          (command "_.fillet" "_p" ent)
          (command "_.pedit" ent "_w" (* dia uf) "")

          (BR-AttachXData ent dia cover mark remk orig_s orig_e)
          (princ (strcat "\nBar " mark " created. Cover: " (rtos cover 2 0) "mm"))
        )
        (princ "\nOffset cancelled.")
      )
    )
  )
  (princ)
)


;; ==========================================================
;; COMMAND 3: RBEDIT
;; Edit dia/cover/mark → auto-updates mandrel + cover offset
;; ==========================================================
(defun c:RBEDIT (/ ent elist xd o_dia o_cov o_mar
                    dcl_id n_dia n_cov n_mar do_red uf
                    o_rad n_rad)
  (vl-load-com)
  (setq uf (BR-UnitFactor))

  (setq ent (car (entsel "\nSelect Rebar to edit: ")))
  (if (and ent (setq elist (entget ent '("ANIKET_REBAR"))))
    (progn
      (setq xd (cdadr (assoc -3 elist)))
      (if xd
        (setq o_dia (cdr (nth 0 xd))
              o_cov (cdr (nth 1 xd))
              o_mar (cdr (nth 2 xd)))
        (setq o_dia 16.0 o_cov 40.0 o_mar "A1")
      )

      (setq dcl_id (load_dialog "BR-Rebar.dcl"))
      (if (not (new_dialog "bredit_dialog" dcl_id)) (exit))

      (set_tile "dia"     (rtos o_dia 2 0))
      (set_tile "cover"   (rtos o_cov 2 0))
      (set_tile "barmark" o_mar)

      (action_tile "accept"
        "(setq n_dia  (distof (get_tile \"dia\"))
               n_cov  (distof (get_tile \"cover\"))
               n_mar  (get_tile \"barmark\")
               do_red (get_tile \"reducelen\"))
         (done_dialog 1)")

      (if (= (start_dialog) 1)
        (progn

          ;; Step 1 — Apply cover offset from original face
          (if (= do_red "1")
            (BR-ApplyCoverFromOrigin ent n_cov)
          )

          ;; Step 2 — Update bar width to new diameter
          (command "_.pedit" ent "_W" (* n_dia uf) "")

          ;; Step 3 — Auto-update mandrel radius per IS 456
          ;; Only re-fillet if diameter actually changed
          (if (/= n_dia o_dia)
            (progn
              (setq o_rad (BR-MandrelRadius o_dia uf)
                    n_rad (BR-MandrelRadius n_dia uf))
              (BR-ApplyMandrel ent n_dia uf)
              (princ (strcat
                "\nMandrel changed: "
                (rtos (* o_rad (/ 1.0 uf)) 2 0) "mm → "
                (rtos (* n_rad (/ 1.0 uf)) 2 0) "mm"
                " (IS 456: " (if (<= n_dia 20.0) "2x" "3x") " dia)"))
            )
          )

          ;; Step 4 — Save updated xdata
          (BR-UpdateXdata ent n_dia n_cov n_mar)

          (princ (strcat
            "\nDone — Mark: " n_mar
            " | Dia: "    (rtos n_dia 2 0) "mm"
            " | Cover: "  (rtos n_cov 2 0) "mm"
            " | Bend R: " (rtos (BR-MandrelRadius n_dia 1.0) 2 0) "mm"))
        )
      )
      (unload_dialog dcl_id)
    )
    (princ "\nNo rebar data found on selected entity.")
  )
  (princ)
)

;; ==========================================================
(princ "\nBR-Rebar v1.4 Loaded — Commands: REBAR | RBOFFSET | RBEDIT")
(princ)