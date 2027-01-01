;;; ===========================================================================
;;; AP_RoundNumbers.lsp
;;; APROUND - rounds the numbers in selected text, MTEXT and block attributes
;;;           to 0 / 1 / 2 / 3 decimals (usual rounding) or to any step
;;           (0.5, 5, 10 ...).
;;; Only a plain number is changed: "1252", "1252,4", "1252.4 mm".
;;; Anything with letters before the number or digits after it ("L=1252",
;;; "DB-04", "1250x300") is left alone and counted as skipped.
;;; Run:    drag the file into the AutoCAD window, type APROUND.
;;; (C) Artem Ponomarev, 2026
;;; ===========================================================================

(vl-load-com)

;; ---- small helpers -----------------------------------------------------------

(defun apround:isdig (c)
  (and c (/= c "") (>= (ascii c) 48) (<= (ascii c) 57)))

(defun apround:count (ch s / n i)
  (setq n 0 i 1)
  (while (<= i (strlen s))
    (if (= (substr s i 1) ch) (setq n (1+ n)))
    (setq i (1+ i)))
  n)

(defun apround:replace (s from to / out i)
  (setq out "" i 1)
  (while (<= i (strlen s))
    (setq out (strcat out (if (= (substr s i 1) from) to (substr s i 1))))
    (setq i (1+ i)))
  out)

(defun apround:fmt (v / s)
  (setq s (rtos v 2 6))
  (if (vl-string-search "." s)
    (progn
      (while (= (substr s (strlen s)) "0")
        (setq s (substr s 1 (1- (strlen s)))))
      (if (= (substr s (strlen s)) ".")
        (setq s (substr s 1 (1- (strlen s)))))))
  s)

;; digits after the point in the step: 0.5 -> 1, 0.25 -> 2, 5 -> 0
(defun apround:stepdec (step / d)
  (setq d 0)
  (while (and (< d 6)
              (> (abs (- step (/ (fix (+ 0.5 (* step (expt 10.0 d))))
                                 (expt 10.0 d))))
                 1e-9))
    (setq d (1+ d)))
  d)

;; "1252.4" / "1252,4" / "1,252.4" -> real
(defun apround:real (num / s nd nc k neg)
  (setq neg (and (> (strlen num) 0) (= (substr num 1 1) "-")))
  (setq s num)
  (if (and (> (strlen s) 0) (member (substr s 1 1) '("-" "+")))
    (setq s (substr s 2)))
  (setq nd (apround:count "." s) nc (apround:count "," s))
  (cond
    ((and (> nd 0) (> nc 0))
     (if (> (vl-string-position 44 s nil T) (vl-string-position 46 s nil T))
       (setq s (apround:replace (apround:replace s "." "") "," "."))
       (setq s (apround:replace s "," ""))))
    ((and (= nd 0) (= nc 1)) (setq s (apround:replace s "," ".")))
    ((and (= nd 0) (> nc 1)) (setq s (apround:replace s "," "")))
    ((> nd 1)
     (setq k (vl-string-search "." s (1+ (vl-string-search "." s))))
     (setq s (substr s 1 k))))
  (if neg (- (atof s)) (atof s)))

;; Splits a plain number: (lead number gap suffix) or nil.
;; lead and gap are spaces, suffix is a short unit without digits.
(defun apround:plain (s / n i lead j num gap suf c)
  (setq n (strlen s) i 1)
  (while (and (<= i n) (= (substr s i 1) " ")) (setq i (1+ i)))
  (setq lead (substr s 1 (1- i)) j i num "")
  (if (and (<= j n) (member (substr s j 1) '("-" "+")))
    (setq num (substr s j 1) j (1+ j)))
  (setq c (if (<= j n) (substr s j 1) ""))
  (if (not (apround:isdig c))
    nil
    (progn
      (while (and (<= j n)
                  (or (apround:isdig (substr s j 1))
                      (member (substr s j 1) '("." ","))))
        (setq num (strcat num (substr s j 1)) j (1+ j)))
      ;; a trailing "." or "," belongs to the sentence, not to the number
      (while (member (substr num (strlen num) 1) '("." ","))
        (setq num (substr num 1 (1- (strlen num))) j (1- j)))
      (setq i j)
      (while (and (<= i n) (= (substr s i 1) " ")) (setq i (1+ i)))
      (setq gap (substr s j (- i j)) suf (substr s i))
      (if (and (<= (strlen suf) 4)
               (not (vl-some 'apround:isdig
                             (apround:chars suf))))
        (list lead num gap suf)
        nil))))

;; every character of a string as a one-character string
(defun apround:chars (s / i out)
  (setq i 1 out nil)
  (while (<= i (strlen s))
    (setq out (cons (substr s i 1) out) i (1+ i)))
  (reverse out))

;; fixed number of decimals whatever DIMZIN of the drawing is
(defun apround:rtos (v dec / z s)
  (setq z (getvar "DIMZIN"))
  (setvar "DIMZIN" 0)
  (setq s (rtos v 2 dec))
  (setvar "DIMZIN" z)
  s)

;; new text for a plain number, nil if the text is not a plain number
(defun apround:convert (s step / p v r dec txt)
  (if (setq p (apround:plain s))
    (progn
      (setq v (apround:real (cadr p)))
      ;; 1e-9: 2.675 is stored as 2.67499999..., a person expects 2.68
      (setq r (* step (fix (+ 0.5 1e-9 (/ (abs v) step)))))
      (if (< v 0) (setq r (- r)))
      (setq dec (apround:stepdec step))
      (setq txt (apround:rtos (abs r) dec))
      (if (and (< r 0) (/= (atof txt) 0.0)) (setq txt (strcat "-" txt)))
      ;; a decimal comma stays a decimal comma
      (if (and (= (apround:count "," (cadr p)) 1)
               (= (apround:count "." (cadr p)) 0))
        (setq txt (apround:replace txt "." ",")))
      (strcat (car p) txt (nth 2 p) (nth 3 p)))
    nil))

;; ---- applying to selected objects ---------------------------------------------

;; returns (rounded already skipped failed)
(defun apround:do (ss step / i e ed typ a ad n-r n-a n-s n-f)
  (setq i 0 n-r 0 n-a 0 n-s 0 n-f 0)
  (defun apround:one (en old / new res)
    (setq new (apround:convert old step))
    (cond
      ((null new) (setq n-s (1+ n-s)))
      ((= new old) (setq n-a (1+ n-a)))
      (t
       (setq res (vl-catch-all-apply
                   'vla-put-TextString
                   (list (vlax-ename->vla-object en) new)))
       (if (vl-catch-all-error-p res)
         (setq n-f (1+ n-f))
         (setq n-r (1+ n-r))))))
  (while (< i (sslength ss))
    (setq e (ssname ss i) ed (entget e) typ (cdr (assoc 0 ed)))
    (cond
      ((= typ "TEXT") (apround:one e (cdr (assoc 1 ed))))
      ((= typ "MTEXT")
       (if (assoc 3 ed)
         (setq n-s (1+ n-s))
         (apround:one e (cdr (assoc 1 ed)))))
      ((and (= typ "INSERT") (= (cdr (assoc 66 ed)) 1))
       (setq a (entnext e))
       (while (and a (= (cdr (assoc 0 (setq ad (entget a)))) "ATTRIB"))
         (apround:one a (cdr (assoc 1 ad)))
         (setq a (entnext a)))))
    (setq i (1+ i)))
  (list n-r n-a n-s n-f))

;; ---- settings -------------------------------------------------------------------

(defun apround:cfg (key def / v)
  (setq v (getcfg (strcat "AppData/APROUND/" key)))
  (if (and v (/= v "")) v def))

;; "2 decimals" for 0.01, "step 5" for 5 ... (what the prompt shows as default)
(defun apround:label (step / d)
  (setq d (apround:stepdec step))
  (if (< (abs (- step (expt 10.0 (- d)))) 1e-9)
    (strcat (itoa d) " decimals")
    (strcat "step " (apround:fmt step))))

;; ---- command ----------------------------------------------------------------------

(defun c:APROUND ( / *error* doc mark step r ss res)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)) mark nil)
  (defun *error* (m)
    (if mark (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (if (and m (not (wcmatch (strcase m) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nAPROUND error: " m)))
    (princ))
  (setq step (atof (apround:cfg "Step" "1")))
  (if (<= step 0) (setq step 1.0))
  ;; usual rounding: 0 / 1 / 2 / 3 decimals; or any step (0.5, 5, 10 ...)
  (initget "0 1 2 3 Step")
  (setq r (getkword (strcat "\nRound to [0/1/2/3 decimals/Step] <"
                            (apround:label step) ">: ")))
  (cond
    ((null r) nil)
    ((= r "Step")
     (setq r (getreal (strcat "\nStep (0.5 / 5 / 10 ...) <" (apround:fmt step) ">: ")))
     (cond
       ((null r) nil)
       ((> r 0) (setq step r))
       (t (princ "\nStep must be above zero, using the previous one."))))
    (t (setq step (expt 10.0 (- (atoi r))))))
  (setcfg "AppData/APROUND/Step" (apround:fmt step))
  (princ "\nSelect text, MTEXT and blocks with attributes: ")
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,INSERT"))))
    (progn
      (vla-StartUndoMark doc)
      (setq mark T)
      (setq res (apround:do ss step))
      (vla-EndUndoMark doc)
      (setq mark nil)
      (princ (strcat "\nAPROUND (step " (apround:fmt step) "): rounded "
                     (itoa (car res)) ", already round " (itoa (cadr res))
                     ", skipped (not a plain number) " (itoa (nth 2 res))
                     (if (> (nth 3 res) 0)
                       (strcat ", could not change " (itoa (nth 3 res)) " (locked layer?)")
                       "")))
      (princ "\nDimensions are not changed: use DIMRND in the dimension style."))
    (princ "\nNothing selected."))
  (princ))

(princ "\nAPROUND loaded - type APROUND to run.")
(princ)
