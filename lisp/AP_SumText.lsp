;;; ===========================================================================
;;; AP_SumText.lsp
;;; APSUM - adds up the numbers you click: text, MTEXT, block attributes,
;;;         dimensions. Any order, any number of clicks.
;;; Run:    drag the file into the AutoCAD window, type APSUM.
;;; (C) Artem Ponomarev, 2026
;;; ===========================================================================

(vl-load-com)

;; ---- small string helpers -------------------------------------------------

(defun apsum:isdig (c)
  (and c (/= c "") (>= (ascii c) 48) (<= (ascii c) 57)))

(defun apsum:alnum (c)
  (or (apsum:isdig c) (/= (strcase c nil) (strcase c t))))

(defun apsum:count (ch s / n i)
  (setq n 0 i 1)
  (while (<= i (strlen s))
    (if (= (substr s i 1) ch) (setq n (1+ n)))
    (setq i (1+ i)))
  n)

(defun apsum:replace (s from to / out i)
  (setq out "" i 1)
  (while (<= i (strlen s))
    (setq out (strcat out (if (= (substr s i 1) from) to (substr s i 1))))
    (setq i (1+ i)))
  out)

;; MTEXT without formatting codes: {} \P \fArial|b0; \C1; ...
(defun apsum:strip-mtext (s / out i n c d)
  (setq out "" i 1 n (strlen s))
  (while (<= i n)
    (setq c (substr s i 1))
    (cond
      ((or (= c "{") (= c "}")) (setq i (1+ i)))
      ((= c "\\")
       (setq d (if (< i n) (substr s (1+ i) 1) ""))
       (cond
         ((member d '("P" "p" "N" "n" "~"))
          (setq out (strcat out " ") i (+ i 2)))
         ((member d '("\\" "{" "}"))
          (setq out (strcat out d) i (+ i 2)))
         (t
          (setq i (+ i 2))
          (while (and (<= i n) (/= (substr s i 1) ";")) (setq i (1+ i)))
          (setq i (1+ i)))))
      (t (setq out (strcat out c) i (1+ i)))))
  out)

;; The first number in a string, or nil.
;;   "L=1250 mm" -> 1250     "1250,5" -> 1250.5     "1,250.5" -> 1250.5
;;   a single comma is a decimal comma; with both present the last one is decimal
(defun apsum:parse (s / n i start j r nd nc neg k)
  (setq n (strlen s) i 1 start nil)
  (while (and (<= i n) (not start))
    (if (apsum:isdig (substr s i 1)) (setq start i) (setq i (1+ i))))
  (if (not start)
    nil
    (progn
      (setq neg (and (> start 1)
                     (= (substr s (1- start) 1) "-")
                     (or (= start 2)
                         (not (apsum:alnum (substr s (- start 2) 1))))))
      (setq j start r "")
      (while (and (<= j n)
                  (or (apsum:isdig (substr s j 1))
                      (member (substr s j 1) '("." ","))))
        (setq r (strcat r (substr s j 1)) j (1+ j)))
      (while (and (> (strlen r) 0) (member (substr r (strlen r) 1) '("." ",")))
        (setq r (substr r 1 (1- (strlen r)))))
      (setq nd (apsum:count "." r) nc (apsum:count "," r))
      (cond
        ((and (> nd 0) (> nc 0))
         ;; both present: the LAST separator is the decimal one
         (if (> (vl-string-position 44 r nil T) (vl-string-position 46 r nil T))
           (setq r (apsum:replace (apsum:replace r "." "") "," "."))
           (setq r (apsum:replace r "," ""))))
        ((and (= nd 0) (= nc 1)) (setq r (apsum:replace r "," ".")))
        ((and (= nd 0) (> nc 1)) (setq r (apsum:replace r "," "")))
        ((> nd 1)
         (setq k (vl-string-search "." r (1+ (vl-string-search "." r))))
         (setq r (substr r 1 k))))
      (if neg (- (atof r)) (atof r)))))

;; 20.5 -> "20.5", 20.0 -> "20"
(defun apsum:fmt (v / s)
  (setq s (rtos v 2 6))
  (if (vl-string-search "." s)
    (progn
      (while (= (substr s (strlen s)) "0")
        (setq s (substr s 1 (1- (strlen s)))))
      (if (= (substr s (strlen s)) ".")
        (setq s (substr s 1 (1- (strlen s)))))))
  s)

;; fixed number of decimals whatever DIMZIN of the drawing is
(defun apsum:rtos (v dec / z s)
  (setq z (getvar "DIMZIN"))
  (setvar "DIMZIN" 0)
  (setq s (rtos v 2 dec))
  (setvar "DIMZIN" z)
  s)

;; ---- reading objects --------------------------------------------------------

(defun apsum:mtext-string (ed)
  (apsum:strip-mtext
    (strcat
      (apply 'strcat
             (mapcar 'cdr
                     (vl-remove-if-not
                       (function (lambda (x) (= (car x) 3))) ed)))
      (cdr (assoc 1 ed)))))

;; it = (handle . ename); mode = "Measurement" or "Text"; real or nil
(defun apsum:value (it mode / ed typ ov)
  (setq ed (entget (cdr it)) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "DIMENSION")
     (setq ov (cdr (assoc 1 ed)))
     (if (or (= mode "Measurement") (not ov) (= ov "")
             (vl-string-search "<>" ov))
       (cdr (assoc 42 ed))
       (apsum:parse (apsum:strip-mtext ov))))
    ((= typ "MTEXT") (apsum:parse (apsum:mtext-string ed)))
    (t (apsum:parse (cdr (assoc 1 ed))))))

;; What the click landed on: the ename of TEXT / MTEXT / ATTRIB / DIMENSION.
;; A dimension is drawn from lines and text inside an anonymous block, so the
;; click itself returns one of those; the DIMENSION is in the container list,
;; and the containers are checked first.
(defun apsum:target (r / dim e typ)
  (setq dim (if (and (= (length r) 4) (cadddr r))
              (car (vl-remove-if-not
                     (function
                       (lambda (c) (= (cdr (assoc 0 (entget c))) "DIMENSION")))
                     (cadddr r)))))
  (cond
    (dim dim)
    (t (setq e (car r) typ (cdr (assoc 0 (entget e))))
       (if (member typ '("TEXT" "MTEXT" "ATTRIB")) e nil))))

;; ---- settings (kept between runs) -------------------------------------------

(defun apsum:cfg (key def / v)
  (setq v (getcfg (strcat "AppData/APSUM/" key)))
  (if (and v (/= v "")) v def))

;; ---- writing the result -----------------------------------------------------

(defun apsum:new-text (p s / h ps)
  (setq h (cdr (assoc 40 (tblsearch "STYLE" (getvar "TEXTSTYLE")))))
  (if (or (null h) (= h 0.0)) (setq h (getvar "TEXTSIZE")))
  (setq ps (and (= (getvar "TILEMODE") 0) (= (getvar "CVPORT") 1)))
  (entmake
    (append
      (list '(0 . "TEXT") (cons 10 (trans p 1 0)) (cons 40 h)
            (cons 1 s) (cons 7 (getvar "TEXTSTYLE")))
      (if ps '((67 . 1)))))
  (princ))

;; ---- command ------------------------------------------------------------------

(defun c:APSUM ( / *error* items r e h v mode dec total skipped ans out o p)
  (defun *error* (m)
    (if (and m (not (wcmatch (strcase m) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nAPSUM error: " m)))
    (princ))
  (setq mode  (apsum:cfg "Mode" "Measurement")
        items nil
        total 0.0)
  (princ "\nAPSUM: click text, MTEXT, attributes or dimensions, in any order.")
  (while (setq r (nentsel "\nClick an object to add <done>: "))
    (cond
      ((setq e (apsum:target r))
       (setq h (cdr (assoc 5 (entget e))))
       (cond
         ((assoc h items) (princ "\n  Already counted, ignored."))
         (t
          (setq items (cons (cons h e) items))
          (setq v (apsum:value (cons h e) mode))
          (if v
            (progn
              (setq total (+ total v))
              (princ (strcat "\n  + " (apsum:fmt v) "    total " (apsum:fmt total))))
            (princ "\n  No number in this object, skipped.")))))
      (t (princ "\n  Not a text, attribute or dimension."))))
  (cond
    ((null items) (princ "\nNothing picked."))
    (t
     ;; dimensions: the measured value or the number typed over it
     (if (vl-some
           (function (lambda (it)
                       (= (cdr (assoc 0 (entget (cdr it)))) "DIMENSION")))
           items)
       (progn
         (initget "Measurement Text")
         (setq ans (getkword
                     (strcat "\nSum dimensions by [Measurement/Text override] <"
                             mode ">: ")))
         (if ans (setq mode ans))
         (setcfg "AppData/APSUM/Mode" mode)))
     (setq total 0.0 skipped 0)
     (foreach it (reverse items)
       (setq v (apsum:value it mode))
       (if v (setq total (+ total v)) (setq skipped (1+ skipped))))
     ;; decimals in the result, remembered
     (setq dec (apsum:cfg "Dec" "1"))
     (initget "0 1 2 3")
     (setq ans (getkword
                 (strcat "\nDecimals in the result [0/1/2/3] <" dec ">: ")))
     (if ans (setq dec ans))
     (setcfg "AppData/APSUM/Dec" dec)
     (setq out (apsum:rtos total (atoi dec)))
     (princ (strcat "\nAPSUM: " (itoa (- (length items) skipped)) " added, total = "
                    out
                    (if (> skipped 0)
                      (strcat "  (" (itoa skipped) " without a number skipped)")
                      "")))
     ;; where to put it
     (initget "New Print")
     (setq o (nentsel
               (strcat "\nClick a text or attribute to write " out
                       " into [New text/Print only] <Print only>: ")))
     (cond
       ((or (null o) (= o "Print")) nil)
       ((= o "New")
        (if (setq p (getpoint "\nInsertion point: "))
          (apsum:new-text p out)))
       ((listp o)
        (setq e (car o))
        (if (member (cdr (assoc 0 (entget e))) '("TEXT" "MTEXT" "ATTRIB"))
          (progn
            (vla-put-TextString (vlax-ename->vla-object e) out)
            (princ "\nAPSUM: result written."))
          (princ "\nNot a text or attribute, result only printed."))))))
  (princ))

(princ "\nAPSUM loaded - type APSUM to run.")
(princ)
