;;; ===================================================================
;;;  ArbabSurveyPts.lsp  -  Free survey point tools for AutoCAD
;;;  by Arbab Ali Thebo, Senior Surveyor / QS  (WhatsApp +92 344 5612046)
;;;
;;;  Commands
;;;    PTLABEL  - number points and label them with E / N / Z
;;;    PTTABLE  - place a coordinate table (PT, EASTING, NORTHING, ELEVATION)
;;;    PTUPD    - refresh labels and table by hand
;;;    PTCSV    - export all points to CSV (PT,E,N,Z) for Total Station
;;;    PTSET    - text height and decimal places
;;;    PTRESET  - forget all point data in this drawing
;;;
;;;  Labels and table update by themselves after MOVE, STRETCH, ROTATE,
;;;  ERASE, grip edits and UNDO. Copied points (COPY / ARRAY / grip copy)
;;;  get the next number and a new label automatically.
;;;  Works with POINT objects and with point blocks (INSERT).
;;;  Free to use and share. Please keep this header.
;;; ===================================================================

(vl-load-com)

(if (not *as-h*)   (setq *as-h* 1.0))   ; text height
(if (not *as-dec*) (setq *as-dec* 3))   ; decimal places

;;; ---------- helpers ----------------------------------------------
(defun as:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))

(defun as:space ()
  (if (= (getvar "CVPORT") 1)
    (vla-get-PaperSpace (as:doc))
    (vla-get-ModelSpace (as:doc))
  )
)

(defun as:split (s d / p r)
  (while (setq p (vl-string-search d s))
    (setq r (cons (substr s 1 p) r)
          s (substr s (+ p 2)))
  )
  (reverse (cons s r))
)

;; returns ename if handle points to a live entity, else nil
(defun as:ok (h / e)
  (if (and h (/= h "") (setq e (handent h)) (entget e)) e nil)
)

(defun as:dict ( / d)
  (if (setq d (dictsearch (namedobjdict) "ARBAB_SURVEY"))
    (cdr (assoc -1 d))
    (dictadd (namedobjdict) "ARBAB_SURVEY"
             (entmakex '((0 . "DICTIONARY") (100 . "AcDbDictionary"))))
  )
)

(defun as:save ( / d xr)
  (setq d (as:dict))
  (if (dictsearch d "DATA") (entdel (dictremove d "DATA")))
  (setq xr (entmakex
             (append '((0 . "XRECORD") (100 . "AcDbXrecord"))
                     (if *as-tbl* (list (cons 3 *as-tbl*)))
                     (mapcar '(lambda (r)
                                (cons 1 (strcat (itoa (car r)) "|" (cadr r) "|" (caddr r))))
                             *as-recs*))))
  (dictadd d "DATA" xr)
)

(defun as:load ( / e p recs)
  (setq *as-recs* nil *as-tbl* nil)
  (if (setq e (dictsearch (as:dict) "DATA"))
    (foreach g e
      (cond
        ((= (car g) 1)
         (setq p (as:split (cdr g) "|"))
         (setq recs (cons (list (atoi (car p)) (cadr p) (caddr p)) recs)))
        ((= (car g) 3) (setq *as-tbl* (cdr g)))
      )
    )
  )
  (setq *as-recs* (reverse recs))
)

(defun as:sorted () (vl-sort *as-recs* '(lambda (a b) (< (car a) (car b)))))

(defun as:nextnum ( / m)
  (setq m 0)
  (foreach r *as-recs* (if (> (car r) m) (setq m (car r))))
  (1+ m)
)

(defun as:known (h / f)
  (foreach r *as-recs* (if (= (cadr r) h) (setq f T)))
  f
)

(defun as:pt (e) (cdr (assoc 10 (entget e))))

(defun as:lbltxt (n p)
  (strcat "PT " (itoa n)
          "\\PE " (rtos (car p) 2 *as-dec*)
          "\\PN " (rtos (cadr p) 2 *as-dec*)
          "\\PZ " (rtos (caddr p) 2 *as-dec*))
)

(defun as:lblpt (p)
  (list (+ (car p) *as-h*) (+ (cadr p) (* 4.5 *as-h*)) (caddr p))
)

(defun as:mklabel (n p / m)
  (setq m (vla-AddMText (as:space) (vlax-3d-point (as:lblpt p)) 0.0 (as:lbltxt n p)))
  (vla-put-Height m *as-h*)
  (vla-get-Handle m)
)

(defun as:addent (e / n)
  (setq n (as:nextnum))
  (setq *as-recs*
         (append *as-recs*
                 (list (list n (cdr (assoc 5 (entget e))) (as:mklabel n (as:pt e))))))
)

;;; ---------- table --------------------------------------------------
(defun as:filltable ( / e tbl n rows need i p)
  (if (setq e (as:ok *as-tbl*))
    (progn
      (setq tbl  (vlax-ename->vla-object e)
            n    (length *as-recs*)
            rows (vla-get-Rows tbl)
            need (+ n 2))
      (vla-put-RegenerateTableSuppressed tbl :vlax-true)
      (cond
        ((< rows need)
         (vla-InsertRows tbl (if (> rows 2) (1- rows) rows)
                        (vla-GetRowHeight tbl (1- rows)) (- need rows)))
        ((and (> rows need) (> n 0))
         (vla-DeleteRows tbl need (- rows need)))
      )
      (setq i 2)
      (foreach r (as:sorted)
        (setq p (as:pt (handent (cadr r))))
        (vla-SetText tbl i 0 (itoa (car r)))
        (vla-SetText tbl i 1 (rtos (car p) 2 *as-dec*))
        (vla-SetText tbl i 2 (rtos (cadr p) 2 *as-dec*))
        (vla-SetText tbl i 3 (rtos (caddr p) 2 *as-dec*))
        (setq i (1+ i))
      )
      (vla-put-RegenerateTableSuppressed tbl :vlax-false)
    )
  )
)

;;; ---------- refresh everything -----------------------------------
(defun as:update ( / keep e l o p)
  (foreach r *as-recs*
    (if (setq e (as:ok (cadr r)))
      (progn
        (setq p (as:pt e))
        (if (setq l (as:ok (caddr r)))
          (progn
            (setq o (vlax-ename->vla-object l))
            (vla-put-TextString o (as:lbltxt (car r) p))
            (vla-put-InsertionPoint o (vlax-3d-point (as:lblpt p))))
          (setq r (list (car r) (cadr r) (as:mklabel (car r) p)))
        )
        (setq keep (cons r keep))
      )
      ;; point was erased -> remove its label too
      (if (setq l (as:ok (caddr r))) (entdel l))
    )
  )
  (setq *as-recs* (reverse keep))
  (as:filltable)
  (as:save)
)

;; after COPY / ARRAY / grip copy: number new points, drop copied labels
(defun as:addcopies ( / e ed ty blks new dels)
  (foreach r *as-recs*
    (if (and (setq e (as:ok (cadr r)))
             (= (cdr (assoc 0 (entget e))) "INSERT"))
      (setq blks (cons (strcase (cdr (assoc 2 (entget e)))) blks))))
  (setq e (if *as-last* (entnext *as-last*) (entnext)))
  (while e
    (setq ed (entget e) ty (cdr (assoc 0 ed)))
    (cond
      ((and (= ty "MTEXT") (wcmatch (cdr (assoc 1 ed)) "PT #*"))
       (setq dels (cons e dels)))
      ((and (or (= ty "POINT")
                (and (= ty "INSERT") (member (strcase (cdr (assoc 2 ed))) blks)))
            (not (as:known (cdr (assoc 5 ed)))))
       (setq new (cons e new)))
    )
    (setq e (entnext e))
  )
  (foreach d dels (entdel d))
  (foreach n (reverse new) (as:addent n))
)

;;; ---------- reactor (auto update) ---------------------------------
(defun as:cws (r a) (setq *as-last* (entlast)))

(defun as:ce (r a / c)
  (setq c (strcase (car a)))
  (if (wcmatch c "MOVE,COPY,STRETCH,ROTATE,MIRROR,SCALE,ERASE,U,UNDO,REDO,GRIP_*,ARRAY*,ALIGN,PASTECLIP,PROPERTIES")
    (vl-catch-all-apply 'as:load))
  (if *as-recs*
    (progn
      (if (wcmatch c "COPY,ARRAY*,MIRROR,GRIP_*,PASTECLIP")
        (vl-catch-all-apply 'as:addcopies))
      (if (wcmatch c "MOVE,COPY,STRETCH,ROTATE,MIRROR,SCALE,ERASE,U,UNDO,REDO,GRIP_*,ARRAY*,ALIGN,PASTECLIP,PROPERTIES")
        (vl-catch-all-apply 'as:update))
    )
  )
)

(if (not *as-cmdr*)
  (setq *as-cmdr*
         (vlr-command-reactor nil '((:vlr-commandWillStart . as:cws)
                                    (:vlr-commandEnded . as:ce))))
)

;;; ---------- commands -----------------------------------------------
(defun c:PTLABEL ( / ss i e n h)
  (as:load)
  (setq h (getreal (strcat "\nText height <" (rtos *as-h* 2 2) ">: ")))
  (if h (setq *as-h* h))
  (setq n (getint (strcat "\nStart number <" (itoa (as:nextnum)) ">: ")))
  (princ "\nSelect points (POINT objects or point blocks): ")
  (if (setq ss (ssget '((0 . "POINT,INSERT"))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i))
        (if (not (as:known (cdr (assoc 5 (entget e)))))
          (progn
            (if (and n (>= n (as:nextnum)))
              (progn
                (setq *as-recs*
                       (append *as-recs*
                               (list (list n (cdr (assoc 5 (entget e)))
                                           (as:mklabel n (as:pt e))))))
                (setq n (1+ n)))
              (as:addent e))
          )
        )
        (setq i (1+ i))
      )
      (as:filltable)
      (as:save)
      (princ (strcat "\n" (itoa (length *as-recs*)) " points labelled. Use PTTABLE for the table."))
    )
  )
  (princ)
)

(defun c:PTTABLE ( / pt tbl e n h)
  (as:load)
  (if (null *as-recs*)
    (princ "\nNo labelled points yet. Run PTLABEL first.")
    (if (setq pt (getpoint "\nPick top-left corner of the coordinate table: "))
      (progn
        (if (setq e (as:ok *as-tbl*)) (entdel e))
        (setq n (length *as-recs*) h *as-h*)
        (setq tbl (vla-AddTable (as:space) (vlax-3d-point pt) (+ n 2) 4 (* 1.8 h) (* 9.0 h)))
        (vla-SetColumnWidth tbl 0 (* 5.0 h))
        (vla-SetTextHeight tbl 7 h)
        (vla-SetText tbl 0 0 "COORDINATE TABLE")
        (vla-SetText tbl 1 0 "PT")
        (vla-SetText tbl 1 1 "EASTING")
        (vla-SetText tbl 1 2 "NORTHING")
        (vla-SetText tbl 1 3 "ELEVATION")
        (setq *as-tbl* (vla-get-Handle tbl))
        (as:filltable)
        (as:save)
        (princ "\nTable placed. It updates when points move.")
      )
    )
  )
  (princ)
)

(defun c:PTUPD ()
  (as:load)
  (as:update)
  (princ (strcat "\nUpdated " (itoa (length *as-recs*)) " points."))
  (princ)
)

(defun c:PTCSV ( / f fn p)
  (as:load)
  (if (null *as-recs*)
    (princ "\nNo labelled points yet.")
    (progn
      (setq fn (strcat (getvar "DWGPREFIX") (vl-filename-base (getvar "DWGNAME")) "_points.csv"))
      (if (setq f (open fn "w"))
        (progn
          (write-line "PT,E,N,Z" f)
          (foreach r (as:sorted)
            (if (as:ok (cadr r))
              (progn
                (setq p (as:pt (handent (cadr r))))
                (write-line (strcat (itoa (car r)) ","
                                    (rtos (car p) 2 *as-dec*) ","
                                    (rtos (cadr p) 2 *as-dec*) ","
                                    (rtos (caddr p) 2 *as-dec*)) f))))
          (close f)
          (princ (strcat "\nSaved: " fn)))
        (princ "\nCould not write the CSV file (save the drawing first).")
      )
    )
  )
  (princ)
)

(defun c:PTSET ( / h d)
  (setq h (getreal (strcat "\nText height <" (rtos *as-h* 2 2) ">: ")))
  (if h (setq *as-h* h))
  (setq d (getint (strcat "\nDecimal places <" (itoa *as-dec*) ">: ")))
  (if d (setq *as-dec* d))
  (c:PTUPD)
)

(defun c:PTRESET ()
  (setq *as-recs* nil *as-tbl* nil)
  (as:save)
  (princ "\nPoint data cleared (labels and table stay as plain objects).")
  (princ)
)

(as:load)
(princ "\nArbab Survey Points loaded: PTLABEL, PTTABLE, PTUPD, PTCSV, PTSET, PTRESET")
(princ "\nFree tool by Arbab Ali Thebo - WhatsApp +92 344 5612046")
(princ)
