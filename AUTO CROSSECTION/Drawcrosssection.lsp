;;; ===============================================================
;;; FILE: Drawcrosssection.lsp (DEBUGGED VERSION)
;;; DESCRIPTION: Generates a Tunnel Cross-Section with:
;;;              - Integrated Arch Block
;;;              - Lane, Shoulder, Drain, Foundation Geometry
;;;              - Automatic Clearance Box & Footpaths
;;;              - PCC Leveling Layer (via ActiveX Offset)
;;;              - Slope Annotations (with Directional Arrows)
;;;
;;; AUTHOR: Aniket Warghat
;;; DATE: 14 JAN 2026
;;; DEBUGGED: 17 JAN 2026
;;; ===============================================================
(vl-load-com)

;;; ===============================================================
;;; 1. ARCH BLOCK DEFINITION
;;; ===============================================================
(defun DefineArchBlock_Internal (BlockTop BlockBottom BlockHeight BlockCount spanCount spacing 
                                 / angle-per-block total-angle radius-inner radius-outer innerPts outerPts i 
                                 rotated-inner rotated-outer basePt baseVec blockName index moveVec extB1 extB2 dx dy len k) 

  (defun polar-point (base ang dist) (list (+ (car base) (* dist (cos ang))) (+ (cadr base) (* dist (sin ang))) 0.0))
  (defun get-socket-extB (ptA ptB / dx dy len)
    (setq dx (- (car ptB) (car ptA)) dy (- (cadr ptB) (cadr ptA)) len (sqrt (+ (* dx dx) (* dy dy))))
    (if (> len 1e-12) (list (+ (car ptB) (* 0.2 (/ dx len))) (+ (cadr ptB) (* 0.2 (/ dy len))) 0.0) ptB))
  (defun DrawSocketToBlock (ptA ptB / dx dy len ux uy extA extB)
    (setq dx (- (car ptB) (car ptA)) dy (- (cadr ptB) (cadr ptA)) len (sqrt (+ (* dx dx) (* dy dy))))
    (if (> len 1e-12) (progn (setq ux (/ dx len) uy (/ dy len))
        (setq extA (list (- (car ptA) (* 0.2 ux)) (- (cadr ptA) (* 0.2 uy)) 0.0) extB (list (+ (car ptB) (* 0.2 ux)) (+ (cadr ptB) (* 0.2 uy)) 0.0))
        (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 100 "AcDbPolyline") (cons 90 4) (cons 70 1)
                       (cons 10 extA) (cons 10 (list (car extA) (- (cadr extA) 0.2))) (cons 10 (list (car extB) (- (cadr extA) 0.2))) (cons 10 extB))))))
  (defun DrawOneSpan (innerPts outerPts moveVec blockCount / shiftedInnerPts shiftedOuterPts m)
    (setq shiftedInnerPts (mapcar '(lambda (p) (mapcar '+ p moveVec)) innerPts))
    (setq shiftedOuterPts (mapcar '(lambda (p) (mapcar '+ p moveVec)) outerPts))
    (entmake (append (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 100 "AcDbPolyline") (cons 90 (* 2 (length innerPts))) (cons 70 1))
                     (mapcar '(lambda (pt) (cons 10 (list (car pt) (cadr pt)))) (append shiftedInnerPts shiftedOuterPts))))
    (setq m 1) (while (< m blockCount) (entmake (list (cons 0 "LINE") (cons 10 (nth m shiftedInnerPts)) (cons 11 (nth (- blockCount m) shiftedOuterPts)))) (setq m (1+ m)))
    (DrawSocketToBlock (nth 0 shiftedInnerPts) (nth blockCount shiftedOuterPts)) (DrawSocketToBlock (nth blockCount shiftedInnerPts) (nth 0 shiftedOuterPts)))

  (setq blockName "ARCHBLOCK")
  (if (tblsearch "BLOCK" blockName) (command "_.-PURGE" "_B" blockName "_N"))
  (setq angle-per-block (* 2 (atan (/ (- BlockTop BlockBottom) (* 2 BlockHeight)))) total-angle (* angle-per-block BlockCount)
        radius-inner (/ BlockBottom (* 2 (sin (/ angle-per-block 2)))) radius-outer (/ BlockTop (* 2 (sin (/ angle-per-block 2)))))
  (setq innerPts '() i 0) (while (<= i BlockCount) (setq innerPts (append innerPts (list (polar-point '(0 0 0) (- (/ total-angle 2) (* i angle-per-block)) radius-inner)))) (setq i (1+ i)))
  (setq outerPts '() i BlockCount) (while (>= i 0) (setq outerPts (append outerPts (list (polar-point '(0 0 0) (- (/ total-angle 2) (* i angle-per-block)) radius-outer)))) (setq i (1- i)))
  (setq rotated-inner (mapcar '(lambda (pt) (list (- (cadr pt)) (car pt) 0.0)) innerPts) rotated-outer (mapcar '(lambda (pt) (list (- (cadr pt)) (car pt) 0.0)) outerPts))
  
  ;; FIX 1: Define k before use
  (setq k (fix (/ BlockCount 2)))
  (setq basePt (if (< (1+ k) (length rotated-inner)) (list (/ (+ (car (nth k rotated-inner)) (car (nth (1+ k) rotated-inner))) 2.0) (/ (+ (cadr (nth k rotated-inner)) (cadr (nth (1+ k) rotated-inner))) 2.0) 0.0) (nth k rotated-inner)))
  
  (setq extB1 (get-socket-extB (nth BlockCount rotated-inner) (nth 0 rotated-outer)) extB2 (get-socket-extB (nth 0 rotated-inner) (nth BlockCount rotated-outer))
        dx (- (car extB2) (car extB1)) dy (- (cadr extB2) (cadr extB1)) len (sqrt (+ (* dx dx) (* dy dy))) baseVec (list (+ dx (* spacing (/ dx len))) (+ dy (* spacing (/ dy len))) 0.0))
  (entmake (list (cons 0 "BLOCK") (cons 2 blockName) (cons 70 0) (cons 10 basePt)))
  (setq index 0) (while (< index spanCount) (DrawOneSpan rotated-inner rotated-outer (list (* index (car baseVec)) (* index (cadr baseVec)) 0.0) BlockCount) (setq index (1+ index)))
  (entmake (list (cons 0 "ENDBLK")))
  (princ "\nIntegrated ARCH_BLOCK defined.")
)


;;; ===============================================================
;;; 2. MAIN TUNNEL ENGINE
;;; ===============================================================
(defun DrawTunnelSection (P0 slopeL slopeR pierHeight cx cy alx aly plx ply prx pry arrx arry / wc widthLane widthMed wcoffset 
                          draindepth drainwidth utilitywidth rightend 
                          fundepth fundepthslope funabtoffset funpieroffset 
                          pierslopeoffset abtslopeoffset valSlopeL valSlopeR halfMed
                          hdepth1 hdepth2 pieroffset abtoffset abttop abtthick pierthick halfpierthick archx archy
                          clearenceht footpathht footpathwt utilitywt abtsb piersb sbht pcc_thk
                          CL0 CL1 CL2 CL3 CL4 CL5 CL6 CL7 CL8 CL9 CL10 CL11
                          CR0 CR1 CR2 CR3 CR4 CR5 CR6 CR7 CR8 CR9 CR10 CR11
                          SR0 SR1 SR2 SR3 SL0 SL1 SL2 SL3
                          d_al pt_al d_pl pt_pl d_pr pt_pr d_arr pt_arr
                          P1 P2 P3 P4 P5 P6 P7 P8 P9 P10
                          PL1 PL2 PL3 PL4 PL5 PL6 PL7 PL8 PL9 PL10 PL11 PL12 PL13 PL14 PL15 PL16  PL17 PL18 PL19 PL20 PL21 PL22 PL23 PL24 PL25 PL26 PL27 PL28 PL29 PL30 PL31 PL32 PL33
                          PR1 PR2 PR3 PR4 PR5 PR6 PR7 PR8 PR9 PR10 PR11 PR12 PR13 PR14 PR15 PR16 PR17 PR18 PR19 PR20 PR21 PR22 PR23 PR24 PR25 PR26 PR27 PR28 PR29 PR30 PR31 PR32 PR33 soffsetL soffsetR
                          ptsBottom entBase offsetEnt entData entData2 topPts bottomPts pt item)

  ;; --- HELPER: Draw Slope Annotation (Text + Arrow) ---
  (defun DrawCircle (centerPt radius layerName colorIndex)
    (entmake 
      (list 
        (cons 0 "CIRCLE") 
        (cons 10 centerPt) 
        (cons 40 radius) 
        (cons 8 layerName)   ;; Layer Name (e.g., "MyLayer")
        (cons 62 colorIndex) ;; Color Index (1=Red, 2=Yellow, 3=Green, 256=ByLayer)
      )
    )
  )
  
  (defun DefineKerbBlocks ( / blockName pTL pTR pBR pBL i1TL i1TR i1BR i1BL i2TL i2TR i2BR i2BL)
    (setq blockName "KERB_FRONT")
    ;; Purge if exists to allow update
    (if (tblsearch "BLOCK" blockName) (command "_.-PURGE" "_B" blockName "_N"))
    ;; Geometry (Metric: 150mm = 0.150m)
    (setq pTL '(0.0 0.0 0.0))
    (setq pTR '(0.150 0.0 0.0))
    (setq pBR '(0.150 -0.150 0.0))
    (setq pBL '(0.0 -0.150 0.0))
    ;; Holes (Metric: 20mm=0.020, 110mm=0.110, 45mm=0.045)
    ;; Top Hole
    (setq i1TL '(0.020 -0.020 0.0))    
    (setq i1TR '(0.130 -0.020 0.0))
    (setq i1BR '(0.130 -0.065 0.0))   
    (setq i1BL '(0.020 -0.065 0.0))
    ;; Bottom Hole
    (setq i2TL '(0.020 -0.085 0.0))    
    (setq i2TR '(0.130 -0.085 0.0))
    (setq i2BR '(0.130 -0.130 0.0))  
    (setq i2BL '(0.020 -0.130 0.0))
    ;; Create Block Definition
    (entmake (list (cons 0 "BLOCK") (cons 2 blockName) (cons 70 0) (cons 10 pTL)))
    ;; Outer Boundary
    (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 100 "AcDbPolyline") (cons 90 4) (cons 70 1)
                  (cons 10 pTL) (cons 10 pTR) (cons 10 pBR) (cons 10 pBL)))
    ;; Hole 1
    (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 100 "AcDbPolyline") (cons 90 4) (cons 70 1)
                  (cons 10 i1TL) (cons 10 i1TR) (cons 10 i1BR) (cons 10 i1BL)))
    ;; Hole 2
    (entmake (list (cons 0 "LWPOLYLINE") (cons 100 "AcDbEntity") (cons 100 "AcDbPolyline") (cons 90 4) (cons 70 1)
                  (cons 10 i2TL) (cons 10 i2TR) (cons 10 i2BR) (cons 10 i2BL)))
    
    (entmake (list (cons 0 "ENDBLK")))
    (princ "\nBlock KERB_FRONT defined in Meters.")
  )
  
  (defun DrawSlopeAnnotation (pCenter pEdge pct / midPt angleRad dist txtPt arrowLen arrowHeadSz pArrowStart pArrowEnd pHead1 pHead2 pHead3 txtRot arrowOffset textOffset dirUp arrowMid currentZ strContent currentScale scaledSize oldDimzin)
        
        ;; 1. Get Current Annotation Scale Factor
        (setq currentScale (/ 1.0 (getvar "CANNOSCALEVALUE")))
        
        ;; 2. Calculate Size (Scale * 0.002)
        (setq scaledSize (* currentScale 0.0025))
        (setq scaledSizeA (* currentScale 0.003))

        ;; 3. Geometry Calculations
        (setq currentZ (caddr pCenter)) 
        (setq midPt (list (/ (+ (car pCenter) (car pEdge)) 2.0) (/ (+ (cadr pCenter) (cadr pEdge)) 2.0) currentZ))
        (setq angleRad (angle pCenter pEdge))
        
        (setq dist 2.0) 
        
        (setq txtRot angleRad)
        (if (and (> txtRot (/ pi 2)) (<= txtRot (* 1.5 pi))) (setq txtRot (+ txtRot pi)))
        (setq dirUp (+ txtRot (/ pi 2)))
        
        (setq arrowOffset 0.25) 
        (setq textOffset 0.3)
        
        (setq arrowMid (polar midPt dirUp arrowOffset)) 
        (setq pArrowStart (polar arrowMid (+ angleRad pi) (/ dist 2.0)))
        (setq pArrowEnd   (polar arrowMid angleRad        (/ dist 2.0)))
        
        ;; 4. Arrow Head Calculation
        (setq arrowHeadSz scaledSizeA) 
        (setq pHead1 pArrowEnd)
        (setq pHead2 (polar (polar pArrowEnd (+ angleRad pi) arrowHeadSz) (+ angleRad (/ pi 2)) (/ arrowHeadSz 3.0)))
        (setq pHead3 (polar (polar pArrowEnd (+ angleRad pi) arrowHeadSz) (- angleRad (/ pi 2)) (/ arrowHeadSz 3.0)))
        
        ;; 5. Format Text with Fixed Precision
        ;; We temporarily set DIMZIN to 0 to force trailing zeros (e.g. show "2.500" not "2.5")
        (setq oldDimzin (getvar "DIMZIN"))
        (setvar "DIMZIN" 0) 
        
        (setq txtPt (polar midPt dirUp textOffset))
        (if (>= pct 0) 
          (setq strContent (strcat "+" (rtos pct 2 3) "%")) 
          (setq strContent (strcat (rtos pct 2 3) "%"))
        )
        
        ;; Restore original DIMZIN setting
        (setvar "DIMZIN" oldDimzin)

        ;; 6. Create Entities
        (entmake (list 
                  (cons 0 "TEXT") 
                  (cons 8 "0") 
                  (cons 62 4) 
                  (cons 7 (getvar "TEXTSTYLE")) 
                  (cons 10 txtPt) 
                  (cons 40 scaledSize) 
                  (cons 1 strContent) 
                  (cons 50 txtRot) 
                  (cons 72 1) 
                  (cons 73 1) 
                  (cons 11 txtPt)
        )) 
        
        (entmake (list (cons 0 "LINE") (cons 8 "0") (cons 62 1) (cons 10 pArrowStart) (cons 11 pArrowEnd)))
        (entmake (list (cons 0 "SOLID") (cons 8 "0") (cons 62 1) (cons 10 pHead1) (cons 11 pHead2) (cons 12 pHead3) (cons 13 pHead3)))
  )
  
  ;;; HELPER: ApplyHatch (Safe + Send to Back + Force Color)
  (defun ApplyHatch (obj selectionSet pattern scale angle layer color / ss lastEnt)
    ;; 1. Validation: Check if 'obj' is a valid entity
    (if (and obj (entget obj)) 
      (progn
        ;; 2. Set Layer & System Variables
        (setvar "CLAYER" layer)
        (setvar "HPNAME" pattern)
        (setvar "HPSCALE" scale)
        (setvar "HPANG" (* angle (/ pi 180.0))) 
        
        ;; Ensure HPCOLOR uses current settings, but we will force it later anyway
        (setvar "HPCOLOR" ".") 

        ;; 3. Execute Hatch
        (setq ss (ssadd))
        (ssadd obj ss)
        (command "_.-HATCH" "_S" ss "" "") 
        
        ;; 4. Get the New Hatch Entity
        (setq lastEnt (entlast)) 
        
        (if lastEnt
          (progn
            ;; A. SEND TO BACK
            (setq ssHatch (ssadd))
            (ssadd lastEnt ssHatch)
            (command "_.DRAWORDER" ssHatch "" "Back")

            ;; B. FORCE COLOR (The Fix)
            ;; We use CHPROP command to hard-code the color on the entity
            (if color
              (command "_.CHPROP" lastEnt "" "_Color" (itoa color) "")
              (command "_.CHPROP" lastEnt "" "_Color" "ByLayer" "")
            )
          )
        )

        ;; 5. Reset System Color
        (setvar "CECOLOR" "ByLayer")
      )
      (princ "\nSkipping Hatch: Invalid Object.")
    )
  )

  ;; --- SAFETY: Replace any NIL inputs with 0.0 ---
  (if (not slopeL) (setq slopeL -2.5)) (if (not slopeR) (setq slopeR -2.5)) (if (not pierHeight) (setq pierHeight 5.0))
  (if (not cx) (setq cx 0.0)) (if (not cy) (setq cy 0.0))
  (if (not alx) (setq alx 0.0)) (if (not aly) (setq aly 0.0)) (if (not plx) (setq plx 0.0)) (if (not ply) (setq ply 0.0))
  (if (not prx) (setq prx 0.0)) (if (not pry) (setq pry 0.0)) (if (not arrx) (setq arrx 0.0)) (if (not arry) (setq arry 0.0))

  ;; --- PARAMETERS & SETTINGS ---
  (setq wc 0.075) (setq widthLane 9.6) (setq widthMed 3.2) (setq wcoffset 0.15)
  (setq draindepth 0.55) (setq drainwidth 1.200) (setq utilitywidth 0.60) (setq rightend 1.28802630911)
  (setq fundepth 1.55) (setq fundepthslope 1.00) (setq funabtoffset 3.00) (setq funpieroffset 1.60)
  (setq pierslopeoffset 0.55) (setq abtslopeoffset 0.55)
  (setq archx 5.45430019674) (setq archy 4.43136514816)
  
  (setq clearenceht 5.50) (setq footpathht 2.75) (setq footpathwt 1.50) (setq utilitywt 0.90)
  (setq abtsb 1.01060105825) (setq piersb 0.10) (setq sbht 0.45320544562)
  (setq pcc_thk 0.075)
  
  (setq hdepth1 0.50) (setq hdepth2 0.55) (setq pieroffset 0.610) (setq abtoffset 11.91799933481)
  (setq abttop 1.920) (setq abtthick 0.9) (setq pierthick 0.8)
  
  ;; --- CALCULATIONS ---
  (setq valSlopeL (/ slopeL 100.0)) (setq valSlopeR (/ slopeR 100.0))
  (setq halfMed (/ widthMed 2.0)) (setq halfpierthick (/ pierthick 2.0))
  
  ;; FIX: Set P0 to the actual input point (grid location)
  (if (not P0) (setq P0 (list 0.0 0.0 0.0)))
  ;; P0 is now the dynamic grid point passed from batch or manual command
  
  ;;--- coordinate calculation ---
  (setq d_al (* -1 (distance (list cx cy) (list alx aly))))
  (setq pt_al (list (+ (car P0) d_al) 0.0 0.0))

  (setq d_pl (* -1 (distance (list cx cy) (list plx ply))))
  (setq pt_pl (list (+ (car P0) d_pl) 0.0 0.0))

  (setq d_pr (distance (list cx cy) (list prx pry)))
  (setq pt_pr (list (+ (car P0) d_pr) 0.0 0.0))

  (setq d_arr (distance (list cx cy) (list arrx arry)))
  (setq pt_arr (list (+ (car P0) d_arr) 0.0 0.0))
  
  ;; --- POINT GENERATION (Centre & Foundation) ---
  (setq P1 (list (car P0) (- (cadr P0) fundepth) (caddr P0)))
  (setq P2 (list (car P0) (+ (cadr P0) pierHeight) (caddr P0)))
  (setq P3 (list (car P2) (- (cadr P2) hdepth1) (caddr P0)))
  (setq P4 (list (car P3) (- (cadr P3) hdepth2) (caddr P0)))
  (setq P5 (list (car P0) (- (cadr P0) 2.5) (caddr P0)))
  (setq P6 (list (car P0) (+ (cadr P0) 11.0) (caddr P0)))
  
  
  ;; --- RIGHT SIDE GEOMETRY ---
  (setq PR1 (list (+ (car P0) halfMed) (cadr P0) (caddr P0)))
  (setq PR4 (list (+ (car PR1) widthLane) (+ (cadr PR1) (* widthLane valSlopeR)) (caddr P0)))
  (setq PR2 (list (car PR1) (+ (cadr PR1) wc) (caddr P0)))
  (setq PR3 (list (car PR4) (+ (cadr PR4) wc) (caddr P0)))
  (setq PR5 (list (- (car PR1) wcoffset) (cadr PR1) (caddr P0)))
  (setq PR6 (list (car PR5) (- (cadr PR5) draindepth) (caddr P0)))
  (setq PR7 (list (- (car PR6) utilitywidth) (cadr PR6) (caddr P0)))
  (setq PR8 (list (- (car PR5) utilitywidth) (cadr PR5) (caddr P0)))
  (setq PR9 (list (+ (car PR4) wcoffset) (cadr PR4) (caddr P0)))
  (setq PR10 (list (car PR9) (- (cadr PR9) draindepth) (caddr P0)))
  (setq PR11 (list (+ (car PR10) drainwidth) (cadr PR10) (caddr P0)))
  (setq PR12 (list (+ (car PR9) drainwidth) (cadr PR9) (caddr P0)))
  (setq PR13 (list (car pt_arr) (cadr PR12) (caddr P0)))
  (setq PR14 (list (car PR13) (- (cadr PR13) fundepth) (caddr P0)))
  (setq PR15 (list (- (car PR14) funabtoffset) (cadr PR14) (caddr P0)))
  (setq soffsetR (- (+ (car PR15) abtslopeoffset) (car PR1)))
  (setq PR19 (list (- (car PR15) abtslopeoffset) (+ (cadr PR1) (* soffsetR valSlopeR)) (caddr P0)))
  (setq PR20 (list (car PR19) (- (cadr PR19) fundepthslope) (caddr P0)))
  ;;pier
  (setq PR21 (list (+ (car pt_pr) pieroffset) (cadr P2) (caddr P0)))
  (setq PR22 (list (car PR21) (- (cadr PR21) hdepth1) (caddr P0)))
  (setq PR23 (list (car pt_pr) (- (cadr PR22) hdepth2) (caddr P0)))
  (setq PR24 (list (car pt_pr) (cadr P0) (caddr P0)))
  (setq PR16 (list (+ (car PR24) funpieroffset) (cadr P1) (caddr P0)))
  ;; Calculate horizontal distance from PR1 to slope point
  (setq soffsetR (- (+ (car PR16) pierslopeoffset) (car PR1)))
  ;; Apply slope to get Y-coordinate
  (setq PR17 (list (+ (car PR16) pierslopeoffset) (+ (cadr PR1) (* soffsetR valSlopeR)) (caddr P0)))
  (setq PR18 (list (+ (car PR16) pierslopeoffset) (- (cadr PR17) fundepthslope) (caddr P0)))
  ;;abutment
  (setq PR29 (list (car PR13) (cadr P2) (caddr P0)))
  (setq PR30 (list (car PR29) (cadr P3) (caddr P0)))
  (setq PR28 (list (- (car PR13) abtthick) (cadr PR13) (caddr P0)))
  (setq PR27 (list (car PR28) (cadr P4) (caddr P0)))
  (setq PR25 (list (- (car PR29) abttop) (cadr P2) (caddr P0)))
  (setq PR26 (list (car PR25) (- (cadr PR25) hdepth1) (caddr P0)))
  ;;arch & haunch fill
  (setq PR31 (list (+ (car PR21) archx) (+ (cadr P2) archy) (caddr P0)))
  (setq PR32 (list (car PR29) (+ (cadr PR31) 0.9) (caddr P0)))
  (setq PR33 (list (+ (car PR14) 0.075) (cadr PR14) (caddr P0)))

  ;; --- RIGHT CLEARANCE BOX (Finds highest point to start) ---
  (if (> slopeR 0)
    (progn (setq CR0 (list (car PR3) (cadr PR3) (caddr P0))) (setq CR1 (list (- (car CR0) widthLane) (cadr CR0) (caddr P0))))
    (progn (setq CR0 (list (car PR2) (cadr PR2) (caddr P0))) (setq CR1 (list (+ (car CR0) widthLane) (cadr CR0) (caddr P0))))
  )
  (setq CR2 (list (car CR1) (+ (cadr CR1) clearenceht) (caddr P0))) (setq CR3 (list (car CR0) (+ (cadr CR0) clearenceht) (caddr P0)))

  ;; --- RIGHT FOOTPATH & UTILITY ---
  (setq CR4 (list (car PR3) (+ (cadr PR3) 0.4) (caddr P0)))
  (setq CR5 (list (+ (car CR4) footpathwt) (cadr CR4) (caddr P0))) (setq CR6 (list (car CR5) (+ (cadr CR5) footpathht) (caddr P0))) (setq CR7 (list (car CR4) (+ (cadr CR4) footpathht) (caddr P0)))
  (setq CR8 (list (car PR2) (+ (cadr PR2) 0.4) (caddr P0)))
  (setq CR9 (list (- (car CR8) utilitywt) (cadr CR8) (caddr P0))) (setq CR10 (list (car CR9) (+ (cadr CR9) footpathht) (caddr P0))) (setq CR11 (list (car CR8) (+ (cadr CR8) footpathht) (caddr P0)))

  ;; --- RIGHT SOCKET BACK ---
  (setq SR0 (list (car PR29) (+ (cadr PR29) sbht) (caddr P0)))
  (setq SR1 (list (+ (car PR31) 6.36369913842) (cadr SR0) (caddr P0)))
  (setq SR2 (list (car P2) (+ (cadr P2) sbht) (caddr P0)))
  (setq SR3 (list (- (car PR31) 6.36369913842) (cadr SR2) (caddr P0)))
  
  ;; RIGHT SIDE ABUTMENT (KR)
  (setq KR1 (list (car PR4) (cadr PR4) (caddr P0)))
  (setq KR2 (list (+ (car PR4) 0.15) (cadr PR4) (caddr P0))) 
  (setq KR111 (list (car KR1) (+ (cadr KR1) 0.075) (caddr P0)))
  (setq KR222 (list (car KR2) (+ (cadr KR2) 0.075) (caddr P0))) ;; Mirror: -0.15 -> +0.15
  ;;
  (setq KR3 (list (car KR2) (+ (cadr KR2) 0.225) (caddr P0)))
  (setq KR33 (list (- (car KR3) 0.15) (cadr KR3) (caddr P0)))
  ;;
  (setq KR4 (list (+ (car KR3) 0.23) (cadr KR3) (caddr P0)))         ;; Mirror: -0.23 -> +0.23
  (setq KR5 (list (car KR4) (+ (cadr KR4) 0.10) (caddr P0)))
  (setq KR6 (list (- (car KR5) 0.08) (cadr KR5) (caddr P0)))         ;; Mirror: +0.08 -> -0.08
  (setq KR7 (list (car KR6) (+ (cadr KR6) 0.15) (caddr P0)))
  (setq KR8 (list (- (car KR7) 0.15) (cadr KR7) (caddr P0)))         ;; Mirror: +0.15 -> -0.15
  (setq KR9 (list (car KR8) (+ (cadr KR8) 0.15) (caddr P0)))
  (setq KR10 (list (- (car KR9) 0.10) (cadr KR9) (caddr P0)))        ;; Mirror: +0.10 -> -0.10
  (setq KR11 (list (- (car KR10) 0.02) (- (cadr KR10) 0.02) (caddr P0))) ;; Mirror: +0.02 -> -0.02
  (setq KR12 (list (- (car KR8) 0.15) (cadr KR8) (caddr P0)))        ;; Mirror: +0.15 -> -0.15
  ;;
  (setq KR13 (list (car PR12) (cadr PR12) (caddr P0)))
  (setq KR14 (list (car PR28) (cadr PR28) (caddr P0)))
  (setq KR15 (list (car KR14) (+ (cadr KR14) 0.475) (caddr P0)))
  (setq KR16 (list (car KR13) (+ (cadr KR13) 0.325) (caddr P0)))
  (setq KR17 (list (+ (car KR16) 0.08) (cadr KR16) (caddr P0)))      ;; Mirror: -0.08 -> +0.08
  (setq KR18 (list (car KR17) (+ (cadr KR17) 0.15) (caddr P0)))
  ;;
  (setq KR19 (list (- (car KR17) 0.005) (cadr KR17) (caddr P0)))     ;; Mirror: +0.005 -> -0.005
  (setq KR20 (list (- (car KR18) 0.005) (cadr KR18) (caddr P0)))     ;; Mirror: +0.005 -> -0.005
  (setq KR21 (list (+ (car KR6) 0.005) (cadr KR6) (caddr P0)))       ;; Mirror: -0.005 -> +0.005
  (setq KR22 (list (+ (car KR7) 0.005) (cadr KR7) (caddr P0)))       ;; Mirror: -0.005 -> +0.005
  ;;
  (setq KR23 (list (- (car KR9) 0.025) (cadr KR9) (caddr P0)))       ;; Mirror: +0.025 -> -0.025
  (setq KR24 (list (- (car KR9) 0.025) (+ (cadr KR9) 1.00) (caddr P0))) ;; Mirror: +0.025 -> -0.025
  (setq KR25 (list (+ (car KR10) 0.025) (+ (cadr KR9) 1.00) (caddr P0))) ;; Mirror: -0.025 -> +0.025
  (setq KR26 (list (+ (car KR10) 0.025) (cadr KR10) (caddr P0)))     ;; Mirror: -0.025 -> +0.025
  ;;
  (setq KR27 (list (- (car KR23) 0.025) (+ (cadr KR23) 0.275) (caddr P0))) ;; Mirror: +0.025 -> -0.025
  (setq KR28 (list (- (car KR23) 0.025) (+ (cadr KR23) 0.55) (caddr P0)))  ;; Mirror: +0.025 -> -0.025
  (setq KR29 (list (- (car KR23) 0.025) (+ (cadr KR23) 0.825) (caddr P0))) ;; Mirror: +0.025 -> -0.025
  ;; RIGHT SIDE PIER (KPR)
  (setq KPR1 (list (car PR1) (cadr PR1) (caddr P0)))
  (setq KPR2 (list (- (car PR1) 0.15) (cadr PR1) (caddr P0)))
  (setq KPR111 (list (car KPR1) (+ (cadr KPR1) 0.075) (caddr P0)))
  (setq KPR222 (list (car KPR2) (+ (cadr KPR2) 0.075) (caddr P0)))   ;; Mirror: +0.15 -> -0.15
  (setq KPR3 (list (car KPR2) (+ (cadr KPR2) 0.225) (caddr P0)))
  (setq KPR33 (list (+ (car KPR3) 0.15) (cadr KPR3) (caddr P0)))
  (setq KPR4 (list (- (car KPR3) 0.23) (cadr KPR3) (caddr P0)))      ;; Mirror: +0.23 -> -0.23
  (setq KPR5 (list (car KPR4) (+ (cadr KPR4) 0.10) (caddr P0)))
  (setq KPR6 (list (+ (car KPR5) 0.08) (cadr KPR5) (caddr P0)))      ;; Mirror: -0.08 -> +0.08
  (setq KPR7 (list (car KPR6) (+ (cadr KPR6) 0.15) (caddr P0)))
  (setq KPR8 (list (+ (car KPR7) 0.15) (cadr KPR7) (caddr P0)))      ;; Mirror: -0.15 -> +0.15
  (setq KPR9 (list (car KPR8) (+ (cadr KPR8) 0.15) (caddr P0)))
  (setq KPR10 (list (+ (car KPR9) 0.10) (cadr KPR9) (caddr P0)))     ;; Mirror: -0.10 -> +0.10
  (setq KPR11 (list (+ (car KPR10) 0.02) (-(cadr KPR10) 0.02) (caddr P0))) ;; Mirror: -0.02 -> +0.02
  (setq KPR12 (list (+ (car KPR8) 0.15) (cadr KPR8) (caddr P0)))     ;; Mirror: -0.15 -> +0.15
  ;;
  (setq KPR13 (list (car PR8) (cadr PR8) (caddr P0)))
  (setq KPR14 (list (car PR24) (cadr PR24) (caddr P0)))
  (setq KPR15 (list (car KPR14) (+ (cadr KPR14) 0.475) (caddr P0)))
  (setq KPR16 (list (car KPR13) (+ (cadr KPR13) 0.325) (caddr P0)))
  (setq KPR17 (list (- (car KPR16) 0.08) (cadr KPR16) (caddr P0)))   ;; Mirror: +0.08 -> -0.08
  (setq KPR18 (list (car KPR17) (+ (cadr KPR17) 0.15) (caddr P0)))
  ;;
  (setq KPR19 (list (+ (car KPR17) 0.005) (cadr KPR17) (caddr P0)))  ;; Mirror: -0.005 -> +0.005
  (setq KPR20 (list (+ (car KPR18) 0.005) (cadr KPR18) (caddr P0)))  ;; Mirror: -0.005 -> +0.005
  (setq KPR21 (list (- (car KPR6) 0.005) (cadr KPR6) (caddr P0)))    ;; Mirror: +0.005 -> -0.005
  (setq KPR22 (list (- (car KPR7) 0.005) (cadr KPR7) (caddr P0)))    ;; Mirror: +0.005 -> -0.005
  ;;
  (setq KPR23 (list (+ (car KPR9) 0.025) (cadr KPR9) (caddr P0)))    ;; Mirror: -0.025 -> +0.025
  (setq KPR24 (list (+ (car KPR9) 0.025) (+ (cadr KPR9) 1.00) (caddr P0))) ;; Mirror: -0.025 -> +0.025
  (setq KPR25 (list (- (car KPR10) 0.025) (+ (cadr KPR9) 1.00) (caddr P0))) ;; Mirror: +0.025 -> -0.025
  (setq KPR26 (list (- (car KPR10) 0.025) (cadr KPR10) (caddr P0)))  ;; Mirror: +0.025 -> -0.025
  ;;
  (setq KPR27 (list (+ (car KPR23) 0.025) (+ (cadr KPR23) 0.275) (caddr P0))) ;; Mirror: -0.025 -> +0.025
  (setq KPR28 (list (+ (car KPR23) 0.025) (+ (cadr KPR23) 0.55) (caddr P0)))  ;; Mirror: -0.025 -> +0.025
  (setq KPR29 (list (+ (car KPR23) 0.025) (+ (cadr KPR23) 0.825) (caddr P0))) ;; Mirror: -0.025 -> +0.025

  ;; ---------------- LEFT SIDE GEOMETRY ----------------
  (setq PL1 (list (- (car P0) halfMed) (cadr P0) (caddr P0)))
  (setq PL4 (list (- (car PL1) widthLane) (+ (cadr PL1) (* widthLane valSlopeL)) (caddr P0)))
  (setq PL2 (list (car PL1) (+ (cadr PL1) wc) (caddr P0)))
  (setq PL3 (list (car PL4) (+ (cadr PL4) wc) (caddr P0)))
  (setq PL5 (list (+ (car PL1) wcoffset) (cadr PL1) (caddr P0)))
  (setq PL6 (list (car PL5) (- (cadr PL5) draindepth) (caddr P0)))
  (setq PL7 (list (+ (car PL6) utilitywidth) (cadr PL6) (caddr P0)))
  (setq PL8 (list (+ (car PL5) utilitywidth) (cadr PL5) (caddr P0)))
  (setq PL9 (list (- (car PL4) wcoffset) (cadr PL4) (caddr P0)))
  (setq PL10 (list (car PL9) (- (cadr PL9) draindepth) (caddr P0)))
  (setq PL11 (list (- (car PL10) drainwidth) (cadr PL10) (caddr P0)))
  (setq PL12 (list (- (car PL9) drainwidth) (cadr PL9) (caddr P0)))
  (setq PL13 (list (car pt_al) (cadr PL12) (caddr P0)))
  (setq PL14 (list (car PL13) (- (cadr PL13) fundepth) (caddr P0)))
  (setq PL15 (list (+ (car PL14) funabtoffset) (cadr PL14) (caddr P0)))  
  (setq soffsetL (- (car PL1) (- (car PL15) abtslopeoffset)))
  (setq PL19 (list (+ (car PL15) abtslopeoffset) (+ (cadr PL1) (* soffsetL valSlopeL)) (caddr P0)))
  (setq PL20 (list (car PL19) (- (cadr PL19) fundepthslope) (caddr P0)))
  ;;pier
  (setq PL21 (list (- (car pt_pl) pieroffset) (cadr P2) (caddr P0)))
  (setq PL22 (list (car PL21) (- (cadr PL21) hdepth1) (caddr P0)))
  (setq PL23 (list (car pt_pl) (- (cadr PL22) hdepth2) (caddr P0)))
  (setq PL24 (list (car pt_pl) (cadr P0) (caddr P0)))
  (setq PL16 (list (- (car PL24) funpieroffset) (cadr P1) (caddr P0)))
  ;; Calculate actual horizontal offset from PL1, then apply slope
  (setq soffsetL (- (car PL1) (- (car PL16) pierslopeoffset)))
  (setq PL17 (list (- (car PL16) pierslopeoffset)(+ (cadr PL1) (* soffsetL valSlopeL)) (caddr P0)))
  (setq PL18 (list (- (car PL16) pierslopeoffset) (- (cadr PL17) fundepthslope) (caddr P0)))
  ;;abutment
  (setq PL29 (list (car PL13) (cadr P2) (caddr P0)))
  (setq PL30 (list (car PL29) (cadr P3) (caddr P0)))
  (setq PL28 (list (+ (car PL13) abtthick) (cadr PL13) (caddr P0)))
  (setq PL27 (list (car PL28) (cadr P4) (caddr P0)))
  (setq PL25 (list (+ (car PL29) abttop) (cadr P2) (caddr P0)))
  (setq PL26 (list (car PL25) (- (cadr PL25) hdepth1) (caddr P0)))
  ;;arch & haunch fill
  (setq PL31 (list (- (car PL21) archx) (+ (cadr P2) archy) (caddr P0)))
  (setq PL32 (list (car PL29) (+ (cadr PL31) 0.9) (caddr P0)))
  (setq PL33 (list (- (car PL14) 0.075) (cadr PL14) (caddr P0)))

  ;; --- LEFT CLEARANCE BOX ---
  (if (> slopeL 0)
    (progn (setq CL0 (list (car PL3) (cadr PL3) (caddr P0))) (setq CL1 (list (+ (car CL0) widthLane) (cadr CL0) (caddr P0))))
    (progn (setq CL0 (list (car PL2) (cadr PL2) (caddr P0))) (setq CL1 (list (- (car CL0) widthLane) (cadr CL0) (caddr P0))))
  )
  (setq CL2 (list (car CL1) (+ (cadr CL1) clearenceht) (caddr P0))) (setq CL3 (list (car CL0) (+ (cadr CL0) clearenceht) (caddr P0)))

  ;; --- LEFT FOOTPATH & UTILITY ---
  (setq CL4 (list (car PL3) (+ (cadr PL3) 0.4) (caddr P0)))
  (setq CL5 (list (- (car CL4) footpathwt) (cadr CL4) (caddr P0))) (setq CL6 (list (car CL5) (+ (cadr CL5) footpathht) (caddr P0))) (setq CL7 (list (car CL4) (+ (cadr CL4) footpathht) (caddr P0)))
  (setq CL8 (list (car PL2) (+ (cadr PL2) 0.4) (caddr P0)))
  (setq CL9 (list (+ (car CL8) utilitywt) (cadr CL8) (caddr P0))) (setq CL10 (list (car CL9) (+ (cadr CL9) footpathht) (caddr P0))) (setq CL11 (list (car CL8) (+ (cadr CL8) footpathht) (caddr P0)))

  ;; --- LEFT SOCKET BACK ---
  (setq SL0 (list (car PL29) (+ (cadr PL29) sbht) (caddr P0)))
  (setq SL1 (list (- (car PL31) 6.36369913842) (cadr SL0) (caddr P0)))
  (setq SL2 (list (car P2) (+ (cadr P2) sbht) (caddr P0)))
  (setq SL3 (list (+ (car PL31) 6.36369913842) (cadr SL2) (caddr P0)))
  
  ;; kerb & railing 
  ;; left side abutment 
  (setq KL1 (list (car PL4) (cadr PL4) (caddr P0)))
  (setq KL2 (list (- (car PL4) 0.15) (cadr PL4) (caddr P0)))
  (setq KL111 (list (car KL1) (+ (cadr KL1) 0.075) (caddr P0)))
  (setq KL222 (list (car KL2) (+ (cadr KL2) 0.075) (caddr P0)))
  (setq KL3 (list (car KL2) (+ (cadr KL2) 0.225) (caddr P0)))
  (setq KL33 (list (+ (car KL3) 0.15) (cadr KL3) (caddr P0)))
  (setq KL4 (list (- (car KL3) 0.23) (cadr KL3) (caddr P0)))
  (setq KL5 (list (car KL4) (+ (cadr KL4) 0.10) (caddr P0)))
  (setq KL6 (list (+ (car KL5) 0.08) (cadr KL5) (caddr P0)))
  (setq KL7 (list (car KL6) (+ (cadr KL6) 0.15) (caddr P0)))
  (setq KL8 (list (+ (car KL7) 0.15) (cadr KL7) (caddr P0)))
  (setq KL9 (list (car KL8) (+ (cadr KL8) 0.15) (caddr P0)))
  (setq KL10 (list (+ (car KL9) 0.10) (cadr KL9) (caddr P0)))
  (setq KL11 (list (+ (car KL10) 0.02) (-(cadr KL10) 0.02) (caddr P0)))
  (setq KL12 (list (+ (car KL8) 0.15) (cadr KL8) (caddr P0)))
  ;;
  (setq KL13 (list (car PL12) (cadr PL12) (caddr P0)))
  (setq KL14 (list (car PL28) (cadr PL28) (caddr P0)))
  (setq KL15 (list (car KL14) (+ (cadr KL14) 0.475) (caddr P0)))
  (setq KL16 (list (car KL13) (+ (cadr KL13) 0.325) (caddr P0)))
  (setq KL17 (list (- (car KL16) 0.08) (cadr KL16) (caddr P0)))
  (setq KL18 (list (car KL17) (+ (cadr KL17) 0.15) (caddr P0)))
  ;;
  (setq KL19 (list (+ (car KL17) 0.005) (cadr KL17) (caddr P0)))
  (setq KL20 (list (+ (car KL18) 0.005) (cadr KL18) (caddr P0)))
  (setq KL21 (list (- (car KL6) 0.005) (cadr KL6) (caddr P0)))
  (setq KL22 (list (- (car KL7) 0.005) (cadr KL7) (caddr P0)))
  ;;
  (setq KL23 (list (+ (car KL9) 0.025) (cadr KL9) (caddr P0)))
  (setq KL24 (list (+ (car KL9) 0.025) (+ (cadr KL9) 1.00) (caddr P0)))
  (setq KL25 (list (- (car KL10) 0.025) (+ (cadr KL9) 1.00) (caddr P0)))
  (setq KL26 (list (- (car KL10) 0.025) (cadr KL10) (caddr P0)))
  ;;
  (setq KL27 (list (+ (car KL23) 0.025) (+ (cadr KL23) 0.275) (caddr P0)))
  (setq KL28 (list (+ (car KL23) 0.025) (+ (cadr KL23) 0.55) (caddr P0)))
  (setq KL29 (list (+ (car KL23) 0.025) (+ (cadr KL23) 0.825) (caddr P0))) 
  ;; left side pier
  (setq KPL1 (list (car PL1) (cadr PL1) (caddr P0)))
  (setq KPL2 (list (+ (car PL1) 0.15) (cadr PL1) (caddr P0)))
  (setq KPL111 (list (car KPL1) (+ (cadr KPL1) 0.075) (caddr P0)))
  (setq KPL222 (list (car KPL2) (+ (cadr KPL2) 0.075) (caddr P0)))
  (setq KPL3 (list (car KPL2) (+ (cadr KPL2) 0.225) (caddr P0)))
  (setq KPL33 (list (- (car KPL3) 0.15) (cadr KPL3) (caddr P0)))
  (setq KPL4 (list (+ (car KPL3) 0.23) (cadr KPL3) (caddr P0)))
  (setq KPL5 (list (car KPL4) (+ (cadr KPL4) 0.10) (caddr P0)))
  (setq KPL6 (list (- (car KPL5) 0.08) (cadr KPL5) (caddr P0)))
  (setq KPL7 (list (car KPL6) (+ (cadr KPL6) 0.15) (caddr P0)))
  (setq KPL8 (list (- (car KPL7) 0.15) (cadr KPL7) (caddr P0)))
  (setq KPL9 (list (car KPL8) (+ (cadr KPL8) 0.15) (caddr P0)))
  (setq KPL10 (list (- (car KPL9) 0.10) (cadr KPL9) (caddr P0)))
  (setq KPL11 (list (- (car KPL10) 0.02) (-(cadr KPL10) 0.02) (caddr P0)))
  (setq KPL12 (list (- (car KPL8) 0.15) (cadr KPL8) (caddr P0)))
  ;;
  (setq KPL13 (list (car PL8) (cadr PL8) (caddr P0)))
  (setq KPL14 (list (car PL24) (cadr PL24) (caddr P0)))
  (setq KPL15 (list (car KPL14) (+ (cadr KPL14) 0.475) (caddr P0)))
  (setq KPL16 (list (car KPL13) (+ (cadr KPL13) 0.325) (caddr P0)))
  (setq KPL17 (list (+ (car KPL16) 0.08) (cadr KPL16) (caddr P0)))
  (setq KPL18 (list (car KPL17) (+ (cadr KPL17) 0.15) (caddr P0)))
  ;;
  (setq KPL19 (list (- (car KPL17) 0.005) (cadr KPL17) (caddr P0)))
  (setq KPL20 (list (- (car KPL18) 0.005) (cadr KPL18) (caddr P0)))
  (setq KPL21 (list (+ (car KPL6) 0.005) (cadr KPL6) (caddr P0)))
  (setq KPL22 (list (+ (car KPL7) 0.005) (cadr KPL7) (caddr P0)))
  ;;
  (setq KPL23 (list (- (car KPL9) 0.025) (cadr KPL9) (caddr P0)))
  (setq KPL24 (list (- (car KPL9) 0.025) (+ (cadr KPL9) 1.00) (caddr P0)))
  (setq KPL25 (list (+ (car KPL10) 0.025) (+ (cadr KPL9) 1.00) (caddr P0)))
  (setq KPL26 (list (+ (car KPL10) 0.025) (cadr KPL10) (caddr P0)))
  ;;
  (setq KPL27 (list (- (car KPL23) 0.025) (+ (cadr KPL23) 0.275) (caddr P0)))
  (setq KPL28 (list (- (car KPL23) 0.025) (+ (cadr KPL23) 0.55) (caddr P0)))
  (setq KPL29 (list (- (car KPL23) 0.025) (+ (cadr KPL23) 0.825) (caddr P0)))


  ;; --- DRAWING COMMANDS ---
  (setvar "OSMODE" 0) (setvar "CMDECHO" 0)
  
  ;;ARCH BLOCKS
  (setvar "CLAYER" "0")
  (command "_.color" "ByLayer") 
  ;; --- CALL ARCH BLOCK DEFINITION ---
  (DefineArchBlock_Internal 0.65 0.61 0.4 25 1 0.2)
  (setvar "CLAYER" "201_M_ARCH")
  (command "_.color" "ByLayer") 
  (command "-INSERT" "ARCHBLOCK" PR31 -1 1 0) 
  (command "-INSERT" "ARCHBLOCK" PL31 -1 1 0)
  
  ;; 1. Structure Lines
  ;;WC
  (setvar "CLAYER" "203_M_DECK")
  (command "_.color" "ByLayer") 
  (command "_.pline" PR1 PR2 PR3 PR4 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 30) 
  (setvar "CLAYER" "203_M_DECK")  
  (command "_.color" "ByLayer") 
  (command "_.pline" PL1 PL2 PL3 PL4 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 30)
  
    ;;kerb & railing
  (setvar "CLAYER" "0")
  (command "_.color" "ByLayer")
  ;; left abutment kerb
  (command "_.pline" KL1 KL111 KL222 KL2 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KL3 KL4 KL5 KL6 KL7 KL8 KL9 KL10 "A" KL11 "L" KL12 KL33 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")  
  (command "_.pline" KL13 KL14 KL15 KL18 KL17 KL16 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")  
  (command "_.pline" KL19 KL20 KL22 KL21 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9) 
  (command "_.color" "8")
  (command "_.pline" KL23 KL24 KL25 KL26 "c")
  (DrawCircle KL27 0.0175 "0" 8)
  (DrawCircle KL28 0.0175 "0" 8)
  (DrawCircle KL29 0.0175 "0" 8)
  ;; left pier kerb
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KPL1 KPL2 KPL222 KPL111 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9) 
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KPL3 KPL4 KPL5 KPL6 KPL7 KPL8 KPL9 KPL10 "A" KPL11 "L" KPL12 KPL33 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9) 
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KPL13 KPL14 KPL15 KPL18 KPL17 KPL16 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9) 
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KPL19 KPL20 KPL22 KPL21 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (command "_.color" "8")
  (command "_.pline" KPL23 KPL24 KPL25 KPL26 "c")
  (DrawCircle KPL27 0.0175 "0" 8)
  (DrawCircle KPL28 0.0175 "0" 8)
  (DrawCircle KPL29 0.0175 "0" 8)
  
  (setvar "CLAYER" "0")
  (command "_.color" "ByLayer")
  ;; right abutment kerb
  (command "_.pline" KR1 KR111 KR222 KR2 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KR3 KR4 KR5 KR6 KR7 KR8 KR9 KR10 "A" KR11 "L" KR12 KR33 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")  
  (command "_.pline" KR13 KR14 KR15 KR18 KR17 KR16 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")  
  (command "_.pline" KR19 KR20 KR22 KR21 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9) 
  (command "_.color" "8")
  (command "_.pline" KR23 KR24 KR25 KR26 "c")
  (DrawCircle KR27 0.0175 "0" 8)
  (DrawCircle KR28 0.0175 "0" 8)
  (DrawCircle KR29 0.0175 "0" 8)
  ;; right pier kerb
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KPR1 KPR2 KPR222 KPR111 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9) 
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KPR3 KPR4 KPR5 KPR6 KPR7 KPR8 KPR9 KPR10 "A" KPR11 "L" KPR12 KPR33 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9) 
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KPR13 KPR14 KPR15 KPR18 KPR17 KPR16 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9) 
  (setvar "CLAYER" "0") (command "_.color" "ByLayer")
  (command "_.pline" KPR19 KPR20 KPR22 KPR21 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (command "_.color" "8")
  (command "_.pline" KPR23 KPR24 KPR25 KPR26 "c")
  (DrawCircle KPR27 0.0175 "0" 8)
  (DrawCircle KPR28 0.0175 "0" 8)
  (DrawCircle KPR29 0.0175 "0" 8)
  
  (setvar "CLAYER" "0")
  (command "_.color" "ByLayer")
  (DefineKerbBlocks)
  (if KL3 (command "-INSERT" "KERB_FRONT" KL3 1 1 0))
  (if KPL3 (command "-INSERT" "KERB_FRONT" KPL3 -1 1 0))
  (if KR3 (command "-INSERT" "KERB_FRONT" KR3 -1 1 0))
  (if KPR3 (command "-INSERT" "KERB_FRONT" KPR3 1 1 0))
  
  ;;PIER
  (setvar "CLAYER" "207_M_PIER")
  (command "_.color" "ByLayer") 
  (command "_.pline" PL24 PL23 PL22 PL21 PR21 PR22 PR23 PR24 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  
  ;;ABUTMENT
  (setvar "CLAYER" "208_M_ABUTMENT")
  (command "_.color" "ByLayer") 
  (command "_.pline" PR13 PR28 PR27 PR26 PR25 PR29 "c") 
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  (setvar "CLAYER" "208_M_ABUTMENT")
  (command "_.color" "ByLayer") 
  (command "_.pline" PL13 PL28 PL27 PL26 PL25 PL29 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)
  
  ;; --- PCC LAYER (CLOSED BAND) - Using Command-based Offset ---
  (setq ptsBottom (list PL33 PL15 PL20 PL18 PL16 PR16 PR18 PR20 PR15 PR33))
  
  ;; Create Temporary OPEN Polyline for Offset
  (setvar "CLAYER" "209_M_FOUNDATION")
  (command "_.color" "ByLayer")
  (command "_.pline")
  (foreach pt ptsBottom (command pt))
  (command "")
  (setq entBase (entlast))
  
  ;; Perform Offset Using Command (More Reliable)
  (command "_.offset" pcc_thk entBase "_non" 
           (list (car (car ptsBottom)) (- (cadr (car ptsBottom)) (* 2 pcc_thk)) 0.0) "")
  (setq offsetEnt (entlast))
  
  ;; Extract Points from Both Polylines
  (if (and entBase offsetEnt (not (equal entBase offsetEnt)))
    (progn
      ;; Get original points
      (setq entData (entget entBase))
      (setq topPts '())
      (foreach item entData
        (if (= (car item) 10)
          (setq topPts (append topPts (list (cdr item))))
        )
      )
      
      ;; Get offset points
      (setq entData2 (entget offsetEnt))
      (setq bottomPts '())
      (foreach item entData2
        (if (= (car item) 10)
          (setq bottomPts (append bottomPts (list (cdr item))))
        )
      )
      
      ;; Reverse bottom points for proper band closure
      (setq bottomPts (reverse bottomPts))
      
      ;; Delete temporary polylines
      (entdel offsetEnt)
      (entdel entBase)
      
      ;; Draw Closed PCC Band
      (setvar "CLAYER" "105_CO_REF")
      (command "_.color" "8")
      (command "_.pline")
      (foreach pt topPts (command pt))
      (foreach pt bottomPts (command pt))
      (command "c")
      (ApplyHatch (entlast) nil "ANSI31" 0.015 0 "104_CO_HATCH" 8)

      (princ "\nPCC Layer created successfully.")
    )
    (progn
      (if entBase (entdel entBase))
      (princ "\n*** WARNING: PCC Offset skipped ***")
    )
  )
    
  ;;FOUNDATION - FIX 2: Removed duplicate PL13
  (setvar "CLAYER" "209_M_FOUNDATION")
  (command "_.color" "ByLayer") 
  (command "_.pline" P0 PR8 PR7 PR6 PR5 PR1 PR4 PR9 PR10 PR11 PR12 PR13 PR14 PR15 PR20 PR18 PR16 PL16 PL18 PL20 PL15 PL14 PL13 PL12 PL11 PL10 PL9 PL4 PL1 PL5 PL6 PL7 PL8 "c")
  (ApplyHatch (entlast) nil "SOLID" 0.05 0 "104_CO_HATCH" 9)  
  
  ;;Haunch Fill
  (setvar "CLAYER" "211_M_WALLS")
  (command "_.color" "ByLayer") 
  (command "_.pline" PL29 PL32 PR32 PR29 "")
   
  ;;Clearance Box & Footpath Outlines
  (setvar "CLAYER" "107_CO_CENTER")
  (command "_.color" "ByLayer") 
  (command "_.pline" CR0 CR1 CR2 CR3 "c") 
  (command "_.pline" CL0 CL1 CL2 CL3 "c")
  (command "_.color" "ByLayer") 
  (command "_.pline" CR4 CR5 CR6 CR7 "c") 
  (command "_.pline" CR8 CR9 CR10 CR11 "c")
  (command "_.color" "ByLayer") 
  (command "_.pline" CL4 CL5 CL6 CL7 "c") 
  (command "_.pline" CL8 CL9 CL10 CL11 "c")
  
  ;;Socket Back Lines
  (setvar "CLAYER" "211_M_WALLS")
  (command "_.color" "ByLayer") 
  (command "_.pline" SR0 SR1 "") 
  (command "_.pline" SL3 SL2 SR2 SR3 "") 
  (command "_.pline" SL0 SL1 "")
  
  ;; alignment line
  (setvar "CLAYER" "107_CO_CENTER")
  (command "_.color" "ByLayer") 
  (command "_.pline" P5 P6 "")
        
  ;;Annotations
  (if (/= slopeR 0.0) (DrawSlopeAnnotation PR1 PR4 slopeR)) 
  (if (/= slopeL 0.0) (DrawSlopeAnnotation PL1 PL4 slopeL))

  ;;; ===============================================================
  ;;; 3. ANNOTATION & DIMENSIONS
  ;;; ===============================================================

  (defun CreateLinearDim (pt1 pt2 offsetPOINT layer)
    
    ;; 1. Ensure Layer Exists
    (if (not (tblsearch "LAYER" layer))
      (command "_.LAYER" "_Make" layer "_Color" "7" "" "")
    )
    
    ;; 2. Execute Command
    (setvar "CLAYER" layer)
    ;; The dimension line will pass exactly through 'offsetPOINT'
    (command "_.DIMLINEAR" "_non" pt1 "_non" pt2 "_non" offsetPOINT)
  )
  
  (defun CreateLinearDimContent (pt1 pt2 offsetPOINT layer content / dim_obj)
    ;; Function to create linear dimension with custom text content
    ;; Arguments:
    ;;   pt1         - First extension line point
    ;;   pt2         - Second extension line point
    ;;   offsetPOINT - Dimension line location
    ;;   layer       - Layer name
    ;;   content     - Custom text (use "<>" to include measurement, or just custom text)
    
    (vl-load-com)
    
    ;; 1. Ensure Layer Exists
    (if (not (tblsearch "LAYER" layer))
      (command "_.LAYER" "_Make" layer "_Color" "7" "" "")
    )
    
    ;; 2. Set Current Layer
    (setvar "CLAYER" layer)
    
    ;; 3. Create Dimension
    (command "_.DIMLINEAR" "_non" pt1 "_non" pt2 "_non" offsetPOINT)
    
    ;; 4. Modify the dimension text with custom content
    (if (and content (/= content ""))
      (progn
        ;; Get the last created dimension
        (setq dim_obj (vlax-ename->vla-object (entlast)))
        
        ;; Set the text override
        (vla-put-textoverride dim_obj content)
      )
    )
    
    T
  )

  (defun CreateText (pt content rotAngle layer justification / currentScale styleData styleHeight baseHeight scaledHeight radAngle hAlign vAlign)

    ;; 1. Ensure Layer Exists
    (if (not (tblsearch "LAYER" layer))
      (command "_.LAYER" "_Make" layer "_Color" "7" "" "")
    )

    ;; 2. Get Current Annotation Scale (e.g., 50.0 for 1:50)
    (setq currentScale (/ 1.0 (getvar "CANNOSCALEVALUE")))

    ;; 3. Determine Base Text Height from Current Style
    ;;    We check the definition of the current style in the symbol table.
    (setq styleData (tblsearch "STYLE" (getvar "TEXTSTYLE")))
    (setq styleHeight (cdr (assoc 40 styleData))) ;; Group 40 is Fixed Height

    (if (> styleHeight 0.0)
      (setq baseHeight styleHeight)       ;; Case A: Style has Fixed Height
      (setq baseHeight (getvar "TEXTSIZE")) ;; Case B: Style is 0, use System Var
    )

    ;; 4. Calculate Final Model Space Height
    ;;    (Base Paper Height * Annotation Scale)
    (setq scaledHeight (* baseHeight currentScale))

    ;; 5. Convert Rotation to Radians
    (setq radAngle (* rotAngle (/ pi 180.0)))

    ;; 6. Determine Alignment Codes (Justification)
    (setq justification (strcase justification))
    
    (cond
      ((= justification "L")  (setq hAlign 0 vAlign 0))
      ((= justification "C")  (setq hAlign 1 vAlign 0))
      ((= justification "R")  (setq hAlign 2 vAlign 0))
      ((= justification "TL") (setq hAlign 0 vAlign 3))
      ((= justification "TC") (setq hAlign 1 vAlign 3))
      ((= justification "TR") (setq hAlign 2 vAlign 3))
      ((= justification "ML") (setq hAlign 0 vAlign 2))
      ((= justification "MC") (setq hAlign 1 vAlign 2))
      ((= justification "MR") (setq hAlign 2 vAlign 2))
      ((= justification "BL") (setq hAlign 0 vAlign 1))
      ((= justification "BC") (setq hAlign 1 vAlign 1))
      ((= justification "BR") (setq hAlign 2 vAlign 1))
      (T (setq hAlign 0 vAlign 0)) ;; Default Left
    )

    ;; 7. Create Entity
    (entmake 
      (list 
        (cons 0 "TEXT") 
        (cons 8 layer) 
        (cons 62 256)                 
        (cons 7 (getvar "TEXTSTYLE")) ;; Use Current Style Name
        (cons 10 pt)                  
        (cons 11 pt)                  
        (cons 40 scaledHeight)        ;; Calculated Height
        (cons 1 content)              
        (cons 50 radAngle)            
        (cons 72 hAlign)              
        (cons 73 vAlign)              
      )
    )
  )
  
  (defun CreateText1 (point text rotation layer justify / oldlayer)
     ;; Function to create multiline text (MTEXT)
    ;; Arguments:
    ;;   point   - Insertion point (list x y z)
    ;;   text    - Text string (use \n for line breaks)
    ;;   rotation - Rotation angle in degrees
    ;;   layer   - Layer name
    ;;   justify - Justification (e.g., "TL", "TC", "TR", "ML", "MC", "MR", "BL", "BC", "BR")
    
    (vl-load-com)
    
    (if point
      (progn
        ;; Change to specified layer if provided
        (if (and layer (/= layer ""))
          (progn
            (setq oldlayer (getvar "CLAYER"))
            (if (tblsearch "LAYER" layer)
              (setvar "CLAYER" layer)
            )
          )
        )
        
        ;; Replace \n with \P for MTEXT line breaks
        (setq text (vl-string-subst "\\P" "\\n" text))
        
        ;; Create MTEXT using ActiveX
        (setq mtext_obj 
          (vla-addmtext 
            (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object)))
            (vlax-3d-point point)
            0.0
            text
          )
        )
        
        ;; Set properties
        (vla-put-attachmentpoint mtext_obj 
          (cond
            ((= justify "TL") 1)
            ((= justify "TC") 2)
            ((= justify "TR") 3)
            ((= justify "ML") 4)
            ((= justify "MC") 5)
            ((= justify "MR") 6)
            ((= justify "BL") 7)
            ((= justify "BC") 8)
            ((= justify "BR") 9)
            (T 5) ; Default to MC
          )
        )
        
        (vla-put-rotation mtext_obj (* rotation (/ pi 180.0)))
        (vla-put-insertionpoint mtext_obj (vlax-3d-point point))
        
        ;; Restore original layer
        (if oldlayer
          (setvar "CLAYER" oldlayer)
        )
        
        T
      )
      nil
    )
  )
  
  (defun CreateVerticalDim (pt1 pt2 offsetPOINT layer)
    
    ;; 1. Ensure Layer Exists
    (if (not (tblsearch "LAYER" layer))
      (command "_.LAYER" "_Make" layer "_Color" "7" "" "")
    )
    
    ;; 2. Execute Command with "_Vertical" Flag
    (setvar "CLAYER" layer)
    ;; The "_Vertical" flag forces AutoCAD to measure Y-axis difference
    (command "_.DIMLINEAR" "_non" pt1 "_non" pt2 "_Vertical" "_non" offsetPOINT)
  )
  
  (defun CreateLeader (p1 p2 text layer / oldlayer)
    ;; Simple function to create a leader
    ;; Arguments:
    ;;   p1    - Arrow point (start)
    ;;   p2    - Text location point
    ;;   text  - Text string
    ;;   layer - Layer name
    
    (if (and p1 p2)
      (progn
        ;; Change to specified layer if provided
        (if (and layer (/= layer ""))
          (progn
            (setq oldlayer (getvar "CLAYER"))
            (if (tblsearch "LAYER" layer)
              (setvar "CLAYER" layer)
            )
          )
        )
        
        ;; Create leader with text at the end (not above line)
        (command "._QLEADER" p1 p2 "" "" text "")
        
        ;; Restore original layer
        (if oldlayer
          (setvar "CLAYER" oldlayer)
        )
        
        T
      )
      nil
    )
  )



  

  (setq offsetx 0.0)
  (setq offsety 1.8)

  (if (<= (cadr PL14) (cadr PR14))
    (progn
      (setq D1 (list (car PL14) (cadr PL14) 0.0))
    )
    (progn
      (setq D1 (list (car PR14) (cadr PR14) 0.0))
    )
  )

  ;; ----- foundation dimensions -----
  ;; linear dims
  (setq offsety 1.5)
  (setq D2 (list (car D1) (- (cadr D1) offsety) 0.0))
  (createlineardim PL14 PR14 D2 "101_CO_DIM")
  ;;
  (setq offsety 1.1)
  (setq D3 (list (car D1) (- (cadr D1) offsety) 0.0))
  (createlineardim PL14 PL15 D3 "101_CO_DIM")
  (createlineardim PL15 PL20 D3 "101_CO_DIM")
  (createlineardim PL20 PL18 D3 "101_CO_DIM")
  (createlineardim PL18 PL16 D3 "101_CO_DIM")
  (createlineardim PL16 PR16 D3 "101_CO_DIM")
  (createlineardim PR16 PR18 D3 "101_CO_DIM")
  (createlineardim PR18 PR20 D3 "101_CO_DIM")
  (createlineardim PR20 PR15 D3 "101_CO_DIM")
  (createlineardim PR15 PR14 D3 "101_CO_DIM")
  ;;
  (setq offsety 1.2)
  (setq D4 (list (car PL14) (+ (cadr PL14) offsety) 0.0))
  (createlineardim PL13 PL12 D4 "101_CO_DIM")
  (setq D4 (list (car PR14) (+ (cadr PR14) offsety) 0.0))
  (createlineardim PR13 PR12 D4 "101_CO_DIM")
  (setq offsety 1.2)
  (setq D5 (list (car PL16) (+ (cadr PL16) offsety) 0.0))
  (createlineardim PL7 PR7 D5 "101_CO_DIM")
  ;; vertical dims
  (setq offsetx 4.8)
  (setq offsety fundepthslope)
  (setq targetX (- (car PL1) offsetx))
  (setq targetY (+ (cadr PL1) (* offsetx valSlopeL)))
  (setq D6 (list targetX targetY 0.0))
  (setq D7 (list targetX (- targetY offsety) 0.0))
  (CreateVerticalDim D6 D7 D6 "101_CO_DIM")
  (setq offsetx 4.8)
  (setq offsety fundepthslope)
  (setq targetX (+ (car PR1) offsetx))
  (setq targetY (+ (cadr PR1) (* offsetx valSlopeR)))
  (setq D6 (list targetX targetY 0.0))
  (setq D7 (list targetX (- targetY offsety) 0.0))
  (CreateVerticalDim D6 D7 D6 "101_CO_DIM")
  ;;
  (setq offsetx 0.6)
  (setq offsety 0.0)
  (setq D8 (list (- (car PL10) offsetx) (cadr PL10) 0.0))
  (setq D9 (list (- (car PL15) offsetx) (cadr PL15) 0.0))
  (CreateVerticalDim D8 D9 D8 "101_CO_DIM")
  (setq D8 (list (+ (car PR10) offsetx) (cadr PR10) 0.0))
  (setq D9 (list (+ (car PR15) offsetx) (cadr PR15) 0.0))
  (CreateVerticalDim D8 D9 D8 "101_CO_DIM")
  (setq offsetx 0.3)
  (setq offsety 0.0)
  (setq D8 (list (+ (car PL6) offsetx) (cadr PL6) 0.0))
  (setq D9 (list (+ (car PL16) offsetx) (cadr PL16) 0.0))
  (CreateVerticalDim D8 D9 D8 "101_CO_DIM")
  (setq D8 (list (- (car PR6) offsetx) (cadr PR6) 0.0))
  (setq D9 (list (- (car PR16) offsetx) (cadr PR16) 0.0))
  (CreateVerticalDim D8 D9 D8 "101_CO_DIM")
  ;;
  (setq offsetx 0.8)
  (setq offsety 0.0)
  (setq D10 (list  (car PL20) (cadr PL20) 0.0))
  (setq D11 (list (car PL15) (cadr PL15) 0.0))
  (setq D12 (list  (- (car PL20) offsetx) (cadr PL20) 0.0))
  (CreateVerticalDim D10 D11 D12 "101_CO_DIM")
  (setq D10 (list  (car PR20) (cadr PR20) 0.0))
  (setq D11 (list (car PR15) (cadr PR15) 0.0))
  (setq D12 (list  (+ (car PR20) offsetx) (cadr PR20) 0.0))
  (CreateVerticalDim D10 D11 D12 "101_CO_DIM")
  (setq D10 (list  (car PL18) (cadr PL18) 0.0))
  (setq D11 (list (car PL16) (cadr PL16) 0.0))
  (setq D12 (list  (+ (car PL18) offsetx) (cadr PL18) 0.0))
  (CreateVerticalDim D10 D11 D12 "101_CO_DIM")
  (setq D10 (list  (car PR18) (cadr PR18) 0.0))
  (setq D11 (list (car PR16) (cadr PR16) 0.0))
  (setq D12 (list  (- (car PR18) offsetx) (cadr PR18) 0.0))
  (CreateVerticalDim D10 D11 D12 "101_CO_DIM")
  ;; multileader
  (setq offsetx 2.5)
  (setq offsety 2.0)
  (setq targetX (- (car PL1) offsetx))
  (setq targetY (+ (cadr PL1) (* offsetx valSlopeL)))
  (setq M1 (list targetX targetY 0.0))
  (setq M2 (list  (- (car M1) 0.3) (- (cadr M1) offsety) 0.0))
  (CreateLeader M1 M2 "WEARING COAT" "102_CO_LEADER") 
  (setq targetX (+ (car PR1) offsetx))
  (setq targetY (+ (cadr PR1) (* offsetx valSlopeR)))
  (setq M1 (list targetX targetY 0.0))
  (setq M2 (list  (+ (car M1) 0.3) (- (cadr M1) offsety) 0.0))
  (CreateLeader M1 M2 "WEARING COAT" "102_CO_LEADER")
  ;; Text
  (setq offsetx 2.0)
  (setq offsety 0.5)
  (setq T1 (list  (+ (car PL16) offsetx) (+ (cadr PL16) offsety) 0.0))
  (CreateText1 T1 "RAFT" 0 "103_CO_TEXT" "MC")
  (setq offsetx 0.60)
  (setq offsety 0.4375)
  (setq T2 (list  (+ (car PL11) offsetx) (+ (cadr PL11) offsety) 0.0))
  (CreateText1 T2 "DRAIN" 0 "103_CO_TEXT" "MC")
  (setq T2 (list  (+ (car PR10) offsetx) (+ (cadr PR10) offsety) 0.0))
  (CreateText1 T2 "DRAIN" 0 "103_CO_TEXT" "MC")
  (setq offsetx 0.35)
  (setq offsety 0.4375)
  (setq T3 (list  (+ (car PL6) offsetx) (+ (cadr PL6) offsety) 0.0))
  (CreateText1 T3 "DRAIN" 90 "103_CO_TEXT" "MC")
  (setq T3 (list  (- (car PR6) offsetx) (+ (cadr PR6) offsety) 0.0))
  (CreateText1 T3 "DRAIN" 90 "103_CO_TEXT" "MC")
  
  ;; ----- Abutment & Pier dimensions -----
  (if (>= (cadr PL14) (cadr PR14))
    (progn
      (setq D1 (list (car PL13) (cadr PL13) 0.0))
    )
    (progn
      (setq D1 (list (car PR13) (cadr PR13) 0.0))
    )
  )
  ;; linear dims
  ;; linear dims (Right Side)
  (setq offsetx 0.0)
  (setq offsety 2.50)
  (setq D2 (list (car D1) (+ (cadr D1) offsety) 0.0))
  (setq D3 (list (car PR13) (cadr D2) 0.0))
  (setq D4 (list (car PR28) (cadr D2) 0.0))
  (setq D5 (list (car PR4) (cadr D2) 0.0))
  (createlineardim D3 D4 D2 "101_CO_DIM")
  (createlineardim D4 D5 D2 "101_CO_DIM")
  ;;
  (setq offsety 2.00)
  (setq D2 (list (car D1) (+ (cadr D1) offsety) 0.0))
  (setq D3 (list (car CR5) (cadr D2) 0.0))
  (setq D4 (list (car CR9) (cadr D2) 0.0))
  (createlineardim D3 D4 D2 "101_CO_DIM")
  ;;
  (setq offsety 1.50)
  (setq D2 (list (car D1) (+ (cadr D1) offsety) 0.0))
  (setq D3 (list (car CR5) (cadr D2) 0.0))
  (setq D4 (list (car PR3) (cadr D2) 0.0))
  (setq D5 (list (car PR2) (cadr D2) 0.0))
  (setq D6 (list (car CR9) (cadr D2) 0.0))
  (createlineardim D3 D4 D2 "101_CO_DIM")
  (CreateLinearDimContent D4 D5 D2 "DIM_LAYER" "CARRIAGE WAY - <> ")
  (createlineardim D5 D6 D2 "101_CO_DIM")
  ;;
  (setq offsety 2.5)
  (setq D2 (list (car D1) (+ (cadr D1) offsety) 0.0))
  (setq D3 (list (car PL24) (cadr D2) 0.0))
  (setq D4 (list (car PR24) (cadr D2) 0.0))
  (setq D5 (list (car PR2) (cadr D2) 0.0))
  (createlineardim D3 D4 D2 "101_CO_DIM")
  (createlineardim D4 D5 D2 "101_CO_DIM")
  ;;
  ;; linear dims (LEFT Side)
  (setq offsetx 0.0)
  (setq offsety 2.5)
  (setq D2 (list (car D1) (+ (cadr D1) offsety) 0.0))
  (setq D3 (list (car PL13) (cadr D2) 0.0))
  (setq D4 (list (car PL28) (cadr D2) 0.0))
  (setq D5 (list (car PL4) (cadr D2) 0.0))
  (createlineardim D3 D4 D2 "101_CO_DIM")
  (createlineardim D4 D5 D2 "101_CO_DIM")
  ;;
  (setq offsety 2.00)
  (setq D2 (list (car D1) (+ (cadr D1) offsety) 0.0))
  (setq D3 (list (car CL5) (cadr D2) 0.0))
  (setq D4 (list (car CL9) (cadr D2) 0.0))
  (createlineardim D3 D4 D2 "101_CO_DIM")
  ;;
  (setq offsety 1.50)
  (setq D2 (list (car D1) (+ (cadr D1) offsety) 0.0))
  (setq D3 (list (car CL5) (cadr D2) 0.0))
  (setq D4 (list (car PL3) (cadr D2) 0.0))
  (setq D5 (list (car PL2) (cadr D2) 0.0))
  (setq D6 (list (car CL9) (cadr D2) 0.0))
  (createlineardim D3 D4 D2 "101_CO_DIM")
  (CreateLinearDimContent D4 D5 D2 "DIM_LAYER" "CARRIAGE WAY - <> ")
  (createlineardim D5 D6 D2 "101_CO_DIM")
  ;;
  (setq offsety 2.5)
  (setq D2 (list (car D1) (+ (cadr D1) offsety) 0.0))
  (setq D3 (list (car PR24) (cadr D2) 0.0))
  (setq D4 (list (car PL24) (cadr D2) 0.0))
  (setq D5 (list (car PL2) (cadr D2) 0.0))
  (createlineardim D4 D5 D2 "101_CO_DIM")
  
  ;; vertical dims
  (setq offsetx 1.50)
  (setq offsety 2.50)
  (setq D3 (list (+ (car CL1) offsetx) (cadr CL1) 0.0))
  (setq D4 (list (+ (car CL2) offsetx) (cadr CL2) 0.0))
  (if (> valSlopeR 0)
  (progn
    (setq D5 (list (- (car CR0) offsetx) (cadr CR1) 0.0))
    (setq D6 (list (- (car CR3) offsetx) (cadr CR2) 0.0))
  )
  (progn
    (setq D5 (list (- (car CR1) offsetx) (cadr CR1) 0.0))
    (setq D6 (list (- (car CR2) offsetx) (cadr CR2) 0.0))
  )
  )
  (CreateVerticalDim D3 D4 D3 "101_CO_DIM")
  (CreateVerticalDim D5 D6 D5 "101_CO_DIM")
  ;; text
  (setq offsetx 0.45)
  (setq offsety 1.50)
  (setq T1 (list  (+ (car PL13) offsetx) (+ (cadr PR13) offsety) 0.0))
  (CreateText1 T1 "ABUT\n-MENT" 0 "103_CO_TEXT" "MC")
  (setq T2 (list  (- (car PR13) offsetx) (+ (cadr PR13) offsety) 0.0))
  (CreateText1 T2 "ABUT\n-MENT" 0 "103_CO_TEXT" "MC")
  (setq offsetx 0.75)
  (setq offsety 0.6)
  (setq T3 (list  (+ (car CL5) offsetx) (+ (cadr CR5) offsety) 0.0))
  (CreateText1 T3 "FOOT\nPATH" 0 "103_CO_TEXT" "MC")
  (setq T4 (list  (- (car CR5) offsetx) (+ (cadr CR5) offsety) 0.0))
  (CreateText1 T4 "FOOT\nPATH" 0 "103_CO_TEXT" "MC")
  (setq offsetx 0.4)
  (setq offsety 1.50)
  (setq T3 (list  (- (car PR24) offsetx) (+ (cadr PR13) offsety) 0.0))
  (CreateText1 T3 "PIER" 0 "103_CO_TEXT" "MC")
  (setq offsetx 0.40)
  (setq offsety 2.00)
  (setq T3 (list (car P2) (+ (cadr P2) offsety) 0.0))
  (CreateText1 T3 "PCC (M10)" 0 "103_CO_TEXT" "MC")
  (setq offsetx 0.40)
  (setq offsety 2.00)
  (setq T3 (list (car P6) (cadr P6) 0.0))
  (CreateText1 T3 "℄ OF CUT & COVER\n    ARCH TUNNEL" 0 "103_CO_TEXT" "ML")
  ;; multileader
  (setq offsetx 5.60430019674)
  (setq offsety 0.10)
  (setq M1 (list  (+ (car PL31) offsetx) (+ (cadr PL21) offsety) 0.0))
  (setq M2 (list  (- (car M1) 1.25) (cadr M1) 0.0))
  (CreateLeader M1 M2 "PRECAST SOCKET" "102_CO_LEADER") 
  (setq M1 (list  (- (car PR31) offsetx) (+ (cadr PR21) offsety) 0.0))
  (setq M2 (list  (+ (car M1) 1.25) (cadr M1) 0.0))
  (CreateLeader M1 M2 "PRECAST SOCKET" "102_CO_LEADER") 
  (setq offsetx 3.11389250419)
  (setq offsety 0.39441734130)
  (setq M1 (list  (+ (car PL31) offsetx) (- (cadr PL31) offsety) 0.0))
  (setq M2 (list  (+ (car M1) 0.5) (+ (cadr M1) 0.5) 0.0))
  (CreateLeader M1 M2 "PRECAST\nBLOCK" "102_CO_LEADER") 
  (setq M3 (list  (- (car PR31) offsetx) (- (cadr PR31) offsety) 0.0))
  (setq M4 (list  (- (car M3) 0.5) (+ (cadr M3) 0.5) 0.0))
  (CreateLeader M3 M4 "PRECAST\nBLOCK" "102_CO_LEADER")

  
  
  
  
  (setvar "CLAYER" "0")
  (command "_.color" "ByLayer")
  (setvar "OSMODE" 1)
  (princ "\nTunnel section complete.")
)







;;; ===============================================================
;;; 4. BATCH PROCESSING COMMAND
;;; ===============================================================
(defun c:DrawMultiSection ( / csvFile fileID line dataList count gridX gridY maxCol row col spacingX spacingY chainage sL sR pH cx cy alx aly plx ply prx pry arrx arry startPt originPt inpCol inpX inpY)
  
  (princ "\n--- BATCH TUNNEL GENERATOR ---")
  
  (setq startPt (getpoint "\nPick Start Point for Grid: "))
  (if (not startPt) (setq startPt '(0 0 0)))

  ;; User Grid Inputs
  (setq inpCol (getint "\nEnter number of columns per row <5>: "))
  (if inpCol (setq maxCol inpCol) (setq maxCol 5))

  (setq inpX (getreal "\nEnter Horizontal (X) Spacing <40>: "))
  (if inpX (setq spacingX inpX) (setq spacingX 40.0))

  (setq inpY (getreal "\nEnter Vertical (Y) Spacing <40>: "))
  (if inpY (setq spacingY inpY) (setq spacingY 40.0))
  
  (setq count 0)

  ;; Select CSV File
  (setq csvFile (getfiled "Select Tunnel Data CSV" "" "csv" 4))
  
  (if csvFile
    (progn
      (setq fileID (open csvFile "r"))
      (read-line fileID) ;; Skip Header
      
      (while (setq line (read-line fileID))
        (setq dataList (CSV->List line))
        
        (if (>= (length dataList) 14)
          (progn
            ;; Extract Data
            (setq chainage (nth 0 dataList))
            (setq sL (atof (CleanString (nth 1 dataList))))
            (setq sR (atof (CleanString (nth 2 dataList))))
            (setq pH (atof (CleanString (nth 3 dataList))))
            
            (setq cx   (atof (CleanString (nth 4 dataList))))
            (setq cy   (atof (CleanString (nth 5 dataList))))
            (setq alx  (atof (CleanString (nth 6 dataList))))
            (setq aly  (atof (CleanString (nth 7 dataList))))
            (setq plx  (atof (CleanString (nth 8 dataList))))
            (setq ply  (atof (CleanString (nth 9 dataList))))
            (setq prx  (atof (CleanString (nth 10 dataList))))
            (setq pry  (atof (CleanString (nth 11 dataList))))
            (setq arrx (atof (CleanString (nth 12 dataList))))
            (setq arry (atof (CleanString (nth 13 dataList))))

            ;; FIX 7: Validate slopes
            (if (and (= sL 0.0) (= sR 0.0))
              (progn
                (princ (strcat "\nWarning: Invalid slope at CH " chainage " - Using defaults"))
                (setq sL -2.5 sR -2.5)
              )
            )

            ;; Calculate Grid Position
            (setq col (rem count maxCol))
            (setq row (fix (/ count maxCol)))
            (setq originPt (list (+ (car startPt) (* col spacingX)) 
                                 (- (cadr startPt) (* row spacingY)) 
                                 0.0))
            
            ;; Draw Section
            (DrawTunnelSection originPt sL sR pH cx cy alx aly plx ply prx pry arrx arry)
            
            ;; Add Label
            (entmake (list (cons 0 "TEXT") 
                           (cons 10 (list (car originPt) (- (cadr originPt) 5.0) 0.0)) 
                           (cons 40 0.5) 
                           (cons 1 (strcat "CH: " chainage)) 
                           (cons 72 1) 
                           (cons 11 (list (car originPt) (- (cadr originPt) 5.0) 0.0))))
            
            (setq count (1+ count))
          )
        )
      )
      (close fileID)
      (princ (strcat "\n" (itoa count) " sections generated successfully."))
    )
    (princ "\nNo file selected.")
  )
  (princ)
)

;;; --- CSV PARSER ---
(defun CSV->List (str / pos lst)
  (while (setq pos (vl-string-search "," str))
    (setq lst (cons (substr str 1 pos) lst))
    (setq str (substr str (+ pos 2)))
  )
  (setq lst (cons str lst))
  (reverse lst)
)

;;; --- STRING CLEANER ---
(defun CleanString (str / )
  (if str
    (progn
      (while (and (> (strlen str) 0) 
                  (or (= (substr str 1 1) " ") 
                      (= (substr str 1 1) "\"")
                      (= (substr str 1 1) "'")))
        (setq str (substr str 2))
      )
      (while (and (> (strlen str) 0) 
                  (or (= (substr str (strlen str) 1) " ") 
                      (= (substr str (strlen str) 1) "\"")
                      (= (substr str (strlen str) 1) "'")))
        (setq str (substr str 1 (1- (strlen str))))
      )
      str
    )
    ""
  )
)

;;; ===============================================================
;;; 5. MANUAL TEST COMMAND
;;; ===============================================================
(defun c:Drawcrosssection (/ ptGrid sL sR ph ptC ptAL ptPL ptPR ptAR cx cy alx aly plx ply prx pry arrx arry)
  (princ "\n--- MANUAL TUNNEL SECTION ---")
  
  ;; 1. WHERE TO DRAW?
  (setq ptGrid (getpoint "\n1. Pick Insertion Point (Grid P0): "))
  (if (not ptGrid) (setq ptGrid '(0.0 0.0 0.0)))

  ;; 2. PARAMETERS
  (setq sL (getreal "\n2. Enter Left Slope % <-2.5>: "))
  (if (not sL) (setq sL -2.5))

  (setq sR (getreal "\n3. Enter Right Slope % <-2.5>: "))
  (if (not sR) (setq sR -2.5))

  (setq ph (getreal "\n4. Enter Pier Height <5.0>: "))
  (if (not ph) (setq ph 5.0))

  ;; 3. SURVEY POINTS (The crucial inputs)
  (princ "\n--- SELECT SURVEY DATA POINTS ---")
  
  (setq ptC (getpoint "\n5. Pick CENTER Point (CX,CY): "))
  (if (not ptC) (setq ptC ptGrid)) ;; Default to 0,0 relative if missed

  (setq ptAL (getpoint "\n6. Pick LEFT ABUTMENT Survey Point (AL): "))
  (if (not ptAL) (setq ptAL (list (- (car ptC) 15.0) (cadr ptC) 0.0)))

  (setq ptPL (getpoint "\n7. Pick LEFT PIER Survey Point (PL): "))
  (if (not ptPL) (setq ptPL (list (- (car ptC) 2.0) (cadr ptC) 0.0)))

  (setq ptPR (getpoint "\n8. Pick RIGHT PIER Survey Point (PR): "))
  (if (not ptPR) (setq ptPR (list (+ (car ptC) 2.0) (cadr ptC) 0.0)))

  (setq ptAR (getpoint "\n9. Pick RIGHT ABUTMENT Survey Point (ARR): "))
  (if (not ptAR) (setq ptAR (list (+ (car ptC) 15.0) (cadr ptC) 0.0)))

  ;; 4. Decompose Points into X/Y Coordinates
  (setq cx   (car ptC)  cy   (cadr ptC))
  (setq alx  (car ptAL) aly  (cadr ptAL))
  (setq plx  (car ptPL) ply  (cadr ptPL))
  (setq prx  (car ptPR) pry  (cadr ptPR))
  (setq arrx (car ptAR) arry (cadr ptAR))

  ;; 5. Execute Main Function
  (DrawTunnelSection ptGrid sL sR ph cx cy alx aly plx ply prx pry arrx arry)
  
  (princ "\nSection created successfully.")
  (princ)
)

(princ "\nTunnel Cross-Section Commands Loaded:")
(princ "\n  DRAWCROSSSECTION - Manual single section (Pick Points)")
(princ "\n  DRAWMULTISECTION - Batch from CSV")
(princ)