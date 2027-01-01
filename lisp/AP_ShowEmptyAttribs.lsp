;; ===========================================================================
;;  APEMPTY - find attributes with an empty value
;;
;;  Walks every block instance in the drawing, checks the whole attribute
;;  chain of each one, and shows which attributes have no value.
;;
;;    APEMPTY            boxes on screen, drawing untouched   (default)
;;      Show             same, explicitly
;;      Mark             write "~" into empty values
;;      Clear            take "~" back out
;;
;;  Boxes are temporary and clear on the next regen - that is the price of
;;  not touching the drawing. A per-block tally is printed as well, so the
;;  numbers stay after the boxes are gone.
;;
;;  (C) Artem Ponomarev, 2026
;;  AutoCAD 2010 and newer.
;; ===========================================================================

(vl-load-com)

(setq APE-MARK "~")

;; A value counts as "no value" when it is missing, empty or whitespace.
(defun ape:blank-p (v)
  (or (null v) (= "" (vl-string-trim " \t" v))))

;; Walk every attributed insert, hand each attribute value to TEST.
;; Returns a list of (attribute-ename . block-name).
;; The WHOLE chain is walked: entnext until the sub-entity stops being an
;; ATTRIB. Checking only the first one misses holes whenever that first
;; attribute happens to be invisible.
(defun ape:scan (test / ss i e nm sub sd out)
  (setq out nil)
  (if (setq ss (ssget "_X" '((0 . "INSERT") (66 . 1))))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq e  (ssname ss i)
              nm (cdr (assoc 2 (entget e)))
              sub (entnext e))
        (while (and sub
                    (setq sd (entget sub))
                    (= "ATTRIB" (cdr (assoc 0 sd))))
          (if (apply test (list (cdr (assoc 1 sd))))
            (setq out (cons (cons sub nm) out)))
          (setq sub (entnext sub)))
        (setq i (1+ i)))))
  (reverse out))

(defun ape:empty-ones ( ) (ape:scan 'ape:blank-p))
(defun ape:marked-ones ( ) (ape:scan '(lambda (v) (= v APE-MARK))))

;; Where the attribute actually sits.
;; Group 10 is the insertion point, but for justified text it is DERIVED
;; from the alignment point and the rendered string width - and the string
;; is empty here, so 10 can sit far from where the text would appear.
;; Group 11 governs in that case.
(defun ape:point (ed / j p)
  (setq j (cond ((cdr (assoc 72 ed))) (0)))
  (setq p (if (= j 0)
            (cdr (assoc 10 ed))
            (cond ((cdr (assoc 11 ed))) ((cdr (assoc 10 ed))))))
  (if p (trans p 0 1)))

(defun ape:height (ed / h)
  (setq h (cdr (assoc 40 ed)))
  (if (or (null h) (<= h 0.0)) 2.5 h))

;; An empty attribute is invisible by definition, so the box is sized from
;; the text HEIGHT - proportional to the drawing, readable at any zoom.
(defun ape:box (ent col / ed p h x y x1 y1 x2 y2)
  (setq ed (entget ent)
        p  (ape:point ed)
        h  (ape:height ed))
  (if p
    (progn
      (setq x  (car p)   y  (cadr p)
            x1 (- x (* 0.6 h)) y1 (- y (* 0.4 h))
            x2 (+ x (* 4.0 h)) y2 (+ y (* 1.4 h)))
      (grdraw (list x1 y1) (list x2 y1) col 1)
      (grdraw (list x2 y1) (list x2 y2) col 1)
      (grdraw (list x2 y2) (list x1 y2) col 1)
      (grdraw (list x1 y2) (list x1 y1) col 1))))

;; Per-block tally. The boxes vanish on the next regen; these numbers do not.
(defun ape:report (lst / tal nm hit)
  (setq tal nil)
  (foreach it lst
    (setq nm (cdr it))
    (if (setq hit (assoc nm tal))
      (setq tal (subst (cons nm (1+ (cdr hit))) hit tal))
      (setq tal (cons (cons nm 1) tal))))
  (foreach it (reverse tal)
    (princ (strcat "\n    " (car it) " - " (itoa (cdr it)))))
  tal)

(defun ape:put (ent val / ed)
  (setq ed (entget ent))
  (entmod (subst (cons 1 val) (assoc 1 ed) ed))
  (entupd ent))

(defun c:APEMPTY ( / k lst n)
  (initget "Show Mark Clear")
  (setq k (getkword "\nEmpty attributes [Show/Mark/Clear] <Show>: "))
  (if (not k) (setq k "Show"))

  (cond

    ((= k "Clear")
     (setq lst (ape:marked-ones) n (length lst))
     (if (= n 0)
       (princ "\nNo marked attributes found.")
       (progn
         (foreach it lst (ape:put (car it) ""))
         (princ (strcat "\nMarker removed from " (itoa n) " attribute(s).")))))

    ((= k "Mark")
     (setq lst (ape:empty-ones) n (length lst))
     (if (= n 0)
       (princ "\nNo empty attributes in this drawing.")
       (progn
         (foreach it lst (ape:put (car it) APE-MARK))
         (princ (strcat "\n" (itoa n) " empty attribute(s) marked with \""
                        APE-MARK "\":"))
         (ape:report lst)
         (princ "\n  Run APEMPTY again with Clear to take the marker out."))))

    (t
     (setq lst (ape:empty-ones) n (length lst))
     (if (= n 0)
       (princ "\nNo empty attributes in this drawing.")
       (progn
         (foreach it lst (ape:box (car it) 1))
         (princ (strcat "\n" (itoa n) " empty attribute(s) found:"))
         (ape:report lst)
         (princ "\n  Boxes are temporary - they clear on the next regen.")
         (princ "\n  Nothing in the drawing was changed.")))))

  (princ))

(princ "\nAPEMPTY loaded - type APEMPTY to find empty attributes.")
(princ)
