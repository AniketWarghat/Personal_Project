;;; NMC-Annotative.lsp
;;; Inserts increasing numbers circled up based on annotation scale
;;; Author: Modified for annotation scale detection
;;; Command: NMCA (Numbers in Circle - Annotative)

(defun c:nmca (/ p n ni ts oecho txt na curstyle cannoscale scalevalue scalefactor circrad txtmult)
  
  ;; Get current text style
  (setq curstyle (getvar "TEXTSTYLE"))
  
  ;; Get current annotation scale
  (setq cannoscale (getvar "CANNOSCALE"))
  
  ;; Extract scale value (e.g., "1:100" -> 100)
  ;; cannoscale format is typically "1:XX" or "X:X"
  (if (setq scalevalue (vl-string-search ":" cannoscale))
    (progn
      ;; Get the number after the colon
      (setq scalefactor (atof (substr cannoscale (+ scalevalue 2))))
    )
    ;; If no colon found, try to parse as number
    (setq scalefactor (atof cannoscale))
  )
  
  ;; Ask user for text size multiplier
  (if txmult
    ()
    (setq txmult 0.002)
  )
  (princ "\n Text size multiplier < ")
  (princ txmult)
  (princ " >? : ")
  (setq txtmult (getreal))
  (if (= txtmult nil)
    (setq txtmult txmult)
    (setq txmult txtmult)
  )
  
  ;; Calculate text size: scale * multiplier (e.g., 100 * 0.002 = 0.2)
  (setq txt (* scalefactor txtmult))
  
  ;; Calculate circle radius based on text multiplier
  ;; Maintain ratio of 0.0025/0.002 = 1.25
  (setq circrad (* scalefactor txtmult 1.25))
  
  (setq ts txt)
  
  ;; Display scale information
  (princ "\n Current Annotation Scale: ")
  (princ cannoscale)
  (princ "\n Text Height: ")
  (princ txt)
  (princ "\n Circle Radius: ")
  (princ circrad)
  
  ;; Initialize increment value
  (if nn (setq nn (fix nn))(setq nn 1))
  (if (= nn 0)(setq nn 1))
  (princ "\n Increment by < ")
  (princ nn)
  (princ " >? : ")
  (setq ni (getint))
  (if (= ni nil)(setq ni nn)(setq nn ni))
  
  ;; Initialize starting number
  (if np
    (setq np (fix np))
    (setq np 1)
  )
  (princ "\n Start or continue with number < ")
  (princ np)
  (princ " >? : ")
  (setq n (getint))
  (if (= n nil)
    (setq n np)
    (setq np n)
  )
  
  ;; Get first insertion point
  (setq p (getpoint "\n Number location: "))
  (setq oecho (getvar "cmdecho"))
  (setvar "cmdecho" 0)
  
  ;; Main loop - insert numbers and circles
  (while p
    (setq na (itoa n))
    
    ;; Create text entity using current text style
    (entmake (list (cons 0 "TEXT")	
                   (cons 10 p)	
                   (cons 11 p)	
                   (cons 1 na)           ; actual text
                   (cons 7 curstyle)     ; use current text style
                   (cons 40 txt)         ; text height based on scale
                   (cons 72 4)           ; center justification
              )
    )
    
    ;; Draw circle with radius based on scale
    (command "circle" p circrad)
    
    ;; Get next point and increment number
    (setq p (getpoint "\n Next number location: ")
          n (+ ni n)
          np n
    )
  )
	 
  (setvar "cmdecho" oecho)
  (princ)
)

(princ "\n NMCA loaded - Type > NMCA < to insert numbers inside circle")
(princ "\n Text size = Scale * Multiplier, Circle radius = Scale * Multiplier * 1.25")
(princ)