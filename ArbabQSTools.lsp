;;; ===================================================================
;;;  ArbabQSTools.lsp  -  Free building takeoff tools for AutoCAD
;;;  by Arbab Ali Thebo, Senior QS / Surveyor  (WhatsApp +92 344 5612046)
;;;
;;;  Commands
;;;    QSSET      - drawing unit (mm/cm/m/inch/feet) and text height
;;;    ROOMQ      - click inside rooms: floor area, skirting, wall plaster,
;;;                 ceiling. Labels each room.
;;;    ROOMTABLE  - table of all rooms picked with ROOMQ (+ CSV)
;;;    ROOMCLEAR  - start a new room list
;;;    TLEN       - total length by layer (walls, beams, pipes, cables)
;;;                 with optional height -> area (brickwork / plaster)
;;;    BCOUNT     - count blocks by name (doors, windows, fixtures,
;;;                 lights, sockets, columns)
;;;
;;;  Every table can also be saved as CSV next to the drawing.
;;;  Openings are NOT deducted from wall areas - deduct doors/windows
;;;  separately (BCOUNT gives you their numbers).
;;;  Free to use and share. Please keep this header.
;;; ===================================================================

(vl-load-com)

;;; ---------- settings / helpers -------------------------------------
(defun qs:space ()
  (if (= (getvar "CVPORT") 1)
    (vla-get-PaperSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
    (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
  )
)

(defun qs:askunit ( / k)
  (initget "Mm Cm Meter Inch Feet")
  (setq k (getkword "\nDrawing unit [Mm/Cm/Meter/Inch/Feet] <Mm>: "))
  (if (null k) (setq k "Mm"))
  (setq *qs-u* k
        *qs-f* (cdr (assoc k '(("Mm" . 0.001) ("Cm" . 0.01) ("Meter" . 1.0)
                                ("Inch" . 0.0254) ("Feet" . 0.3048)))))
  (setq *qs-h* (cdr (assoc k '(("Mm" . 200.0) ("Cm" . 20.0) ("Meter" . 0.2)
                                ("Inch" . 8.0) ("Feet" . 0.67)))))
  (princ (strcat "\nUnit: " k ".  Text height: " (rtos *qs-h* 2 2)))
)

(defun qs:unit () (if (not *qs-f*) (qs:askunit)))

(defun qs:m   (L) (* L *qs-f*))                        ; length -> m
(defun qs:ft  (L) (/ (* L *qs-f*) 0.3048))             ; length -> ft
(defun qs:m2  (A) (* A *qs-f* *qs-f*))                 ; area -> m2
(defun qs:sft (A) (* (qs:m2 A) 10.7639104))            ; area -> sft
(defun qs:r   (x d) (rtos x 2 d))

(defun qs:table (pt title heads rows / n c tbl h i j)
  (setq n (length rows) c (length heads) h *qs-h*)
  (setq tbl (vla-AddTable (qs:space) (vlax-3d-point pt) (+ n 2) c (* 1.8 h) (* 11.0 h)))
  (vla-put-RegenerateTableSuppressed tbl :vlax-true)
  (vla-SetTextHeight tbl 7 h)
  (vla-SetText tbl 0 0 title)
  (setq j 0)
  (foreach x heads (vla-SetText tbl 1 j x) (setq j (1+ j)))
  (setq i 2)
  (foreach r rows
    (setq j 0)
    (foreach x r (vla-SetText tbl i j x) (setq j (1+ j)))
    (setq i (1+ i))
  )
  (vla-put-RegenerateTableSuppressed tbl :vlax-false)
  tbl
)

(defun qs:join (lst / s)
  (setq s (car lst))
  (foreach x (cdr lst) (setq s (strcat s "," x)))
  s
)

(defun qs:csv (suffix heads rows / fn f)
  (setq fn (strcat (getvar "DWGPREFIX") (vl-filename-base (getvar "DWGNAME")) "_" suffix ".csv"))
  (if (setq f (open fn "w"))
    (progn
      (write-line (qs:join heads) f)
      (foreach r rows (write-line (qs:join (mapcar '(lambda (x) (vl-string-subst "" "," x)) r)) f))
      (close f)
      (princ (strcat "\nCSV saved: " fn)))
    (princ "\nCould not save CSV (save the drawing first).")
  )
)

;; ask for table point and CSV, then output
(defun qs:output (title suffix heads rows / pt k)
  (if (setq pt (getpoint "\nPick table corner (Enter = no table): "))
    (qs:table pt title heads rows))
  (initget "Yes No")
  (setq k (getkword "\nSave CSV too? [Yes/No] <No>: "))
  (if (= k "Yes") (qs:csv suffix heads rows))
)

;;; ---------- QSSET ----------------------------------------------------
(defun c:QSSET ( / h)
  (qs:askunit)
  (setq h (getreal (strcat "\nText height <" (rtos *qs-h* 2 2) ">: ")))
  (if h (setq *qs-h* h))
  (princ)
)

;;; ---------- ROOMQ ----------------------------------------------------
(defun qs:newents (from / e l)
  (setq e (if from (entnext from) (entnext)))
  (while e (setq l (cons e l) e (entnext e)))
  (reverse l)
)

(defun c:ROOMQ ( / ce ht pt nm before new objs areas outer a per m sft perft wall ins)
  (qs:unit)
  (setq ht (getreal (strcat "\nPlaster / wall height in FEET <"
                            (rtos (if *qs-ht* *qs-ht* 10.0) 2 2) ">: ")))
  (setq *qs-ht* (cond (ht) (*qs-ht*) (10.0)))
  (setq ce (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (while (setq pt (getpoint "\nClick inside a room (Enter to finish): "))
    (setq nm (getstring T "\nRoom name: "))
    (if (= nm "") (setq nm (strcat "Room " (itoa (1+ (length *qs-rooms*))))))
    (setq before (entlast))
    (command "_.-BOUNDARY" pt "")
    (setq new (vl-remove-if-not
                '(lambda (e) (wcmatch (cdr (assoc 0 (entget e))) "LWPOLYLINE,POLYLINE,REGION"))
                (qs:newents before)))
    (if new
      (progn
        (setq objs  (mapcar 'vlax-ename->vla-object new)
              areas (mapcar 'vla-get-Area objs)
              outer (apply 'max areas)
              a     (- (* 2 outer) (apply '+ areas))   ; outer minus islands
              per   0.0)
        (foreach o objs
          (setq per (+ per (if (vlax-property-available-p o 'Length)
                             (vla-get-Length o) (vla-get-Perimeter o)))))
        (foreach e new (entdel e))
        (setq sft   (qs:sft a)
              m     (qs:m2 a)
              perft (qs:ft per)
              wall  (* perft *qs-ht*))
        (setq ins (vla-AddMText (qs:space) (vlax-3d-point pt) 0.0
                    (strcat nm "\\P" (qs:r sft 1) " sft (" (qs:r m 2) " m2)")))
        (vla-put-Height ins *qs-h*)
        (vla-put-AttachmentPoint ins 5)
        (vla-put-InsertionPoint ins (vlax-3d-point pt))
        (setq *qs-rooms* (append *qs-rooms* (list (list nm sft m perft wall))))
        (princ (strcat "\n" nm ": floor " (qs:r sft 1) " sft, skirting " (qs:r perft 1)
                       " rft, wall plaster " (qs:r wall 1) " sft")))
      (princ "\nNo closed boundary found here. Check that the walls are closed.")
    )
  )
  (setvar "CMDECHO" ce)
  (princ (strcat "\n" (itoa (length *qs-rooms*)) " rooms in list. Use ROOMTABLE."))
  (princ)
)

(defun c:ROOMTABLE ( / rows ts tm tp tw)
  (if (null *qs-rooms*)
    (princ "\nNo rooms yet. Run ROOMQ first.")
    (progn
      (setq ts 0.0 tm 0.0 tp 0.0 tw 0.0)
      (foreach r *qs-rooms*
        (setq rows (cons (list (nth 0 r) (qs:r (nth 1 r) 1) (qs:r (nth 2 r) 2)
                               (qs:r (nth 3 r) 1) (qs:r (nth 4 r) 1) (qs:r (nth 1 r) 1))
                         rows)
              ts (+ ts (nth 1 r)) tm (+ tm (nth 2 r))
              tp (+ tp (nth 3 r)) tw (+ tw (nth 4 r))))
      (setq rows (reverse (cons (list "TOTAL" (qs:r ts 1) (qs:r tm 2) (qs:r tp 1) (qs:r tw 1) (qs:r ts 1))
                                rows)))
      (qs:output (strcat "ROOM QUANTITIES (wall ht " (rtos *qs-ht* 2 2) " ft, openings not deducted)")
                 "rooms"
                 '("ROOM" "FLOOR (sft)" "FLOOR (m2)" "SKIRTING (rft)" "WALL PLASTER (sft)" "CEILING (sft)")
                 rows)
    )
  )
  (princ)
)

(defun c:ROOMCLEAR ()
  (setq *qs-rooms* nil)
  (princ "\nRoom list cleared.")
  (princ)
)

;;; ---------- TLEN -----------------------------------------------------
(defun c:TLEN ( / ss i e lay len x data ht rows tl)
  (qs:unit)
  (princ "\nSelect lines / polylines / arcs (walls, beams, pipes, cables): ")
  (if (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,SPLINE,ELLIPSE"))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e   (ssname ss i)
              lay (cdr (assoc 8 (entget e)))
              len (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)))
        (if (setq x (assoc lay data))
          (setq data (subst (list lay (1+ (cadr x)) (+ (caddr x) len)) x data))
          (setq data (cons (list lay 1 len) data)))
        (setq i (1+ i))
      )
      (setq data (vl-sort data '(lambda (a b) (< (car a) (car b)))))
      (setq ht (getreal "\nHeight in FEET to get area (Enter = length only): "))
      (setq tl 0.0)
      (foreach d data
        (setq tl (+ tl (caddr d)))
        (setq rows (cons (append (list (car d) (itoa (cadr d))
                                       (qs:r (qs:m (caddr d)) 2) (qs:r (qs:ft (caddr d)) 2))
                                 (if ht (list (qs:r (* ht (qs:ft (caddr d))) 1))))
                         rows))
        (princ (strcat "\n  " (car d) ": " (qs:r (qs:ft (caddr d)) 2) " rft")))
      (setq rows (reverse (cons (append (list "TOTAL" (itoa (sslength ss))
                                              (qs:r (qs:m tl) 2) (qs:r (qs:ft tl) 2))
                                        (if ht (list (qs:r (* ht (qs:ft tl)) 1))))
                                rows)))
      (princ (strcat "\nTOTAL: " (qs:r (qs:ft tl) 2) " rft  (" (qs:r (qs:m tl) 2) " m)"))
      (qs:output "LENGTH BY LAYER" "lengths"
                 (append '("LAYER" "NOS" "LENGTH (m)" "LENGTH (rft)")
                         (if ht (list (strcat "AREA @" (rtos ht 2 2) " ft (sft)"))))
                 rows)
    )
  )
  (princ)
)

;;; ---------- BCOUNT ---------------------------------------------------
(defun c:BCOUNT ( / k ss i e nm x data rows tot)
  (qs:unit)
  (initget "All Select")
  (setq k (getkword "\nCount blocks in [All/Select] <Select>: "))
  (setq ss (if (= k "All")
             (ssget "_X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB"))))
             (ssget '((0 . "INSERT")))))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e  (ssname ss i)
              nm (vl-catch-all-apply 'vla-get-EffectiveName (list (vlax-ename->vla-object e))))
        (if (vl-catch-all-error-p nm) (setq nm (cdr (assoc 2 (entget e)))))
        (if (not (wcmatch nm "`**"))
          (if (setq x (assoc nm data))
            (setq data (subst (cons nm (1+ (cdr x))) x data))
            (setq data (cons (cons nm 1) data))))
        (setq i (1+ i))
      )
      (setq data (vl-sort data '(lambda (a b) (< (strcase (car a)) (strcase (car b))))))
      (setq tot 0)
      (foreach d data
        (setq tot (+ tot (cdr d)))
        (setq rows (cons (list (car d) (itoa (cdr d))) rows))
        (princ (strcat "\n  " (car d) ": " (itoa (cdr d)))))
      (setq rows (reverse (cons (list "TOTAL" (itoa tot)) rows)))
      (qs:output "BLOCK COUNT" "blocks" '("BLOCK" "QTY") rows)
    )
  )
  (princ)
)

(princ "\nArbab QS Tools loaded: QSSET, ROOMQ, ROOMTABLE, ROOMCLEAR, TLEN, BCOUNT")
(princ "\nFree tool by Arbab Ali Thebo - WhatsApp +92 344 5612046")
(princ)
