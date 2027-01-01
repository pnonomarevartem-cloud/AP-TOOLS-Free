;; =========================================================================
;;
;; APLAYOUTS - layout manager
;;
;;   Lists every layout with a count, lets you select several and delete
;;   or renumber them in one go.
;;
;;  (C) Artem Ponomarev, 2026
;;  AutoCAD 2010 and newer.
;; =========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; layout access
;;; --------------------------------------------------------------------------

(defun lm:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))

;; ((name . vlaobject) ...) for paper space layouts, in tab order
(defun lm:layouts ( / lst)
  (vlax-for l (vla-get-Layouts (lm:doc))
    (if (/= (strcase (vla-get-Name l)) "MODEL")
      (setq lst (cons (cons (vla-get-Name l) l) lst))))
  (vl-sort lst
    '(lambda (a b) (< (vla-get-TabOrder (cdr a)) (vla-get-TabOrder (cdr b))))))

;; "0 3 4" -> (0 3 4)   (list_box returns the picked indexes like this)
(defun lm:parse-sel (str / i n c cur out)
  (setq out nil cur "" i 1 n (strlen str))
  (while (<= i n)
    (setq c (substr str i 1))
    (if (= c " ")
      (progn (if (/= cur "") (setq out (cons (atoi cur) out))) (setq cur ""))
      (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (if (/= cur "") (setq out (cons (atoi cur) out)))
  (reverse out))

;; (0 1 2 ... n-1)
(defun lm:seq (n / i out)
  (setq i 0 out nil)
  (repeat n (setq out (cons i out) i (1+ i)))
  (reverse out))

;;; --------------------------------------------------------------------------
;;; the dialog layout
;;; --------------------------------------------------------------------------

(defun lm:write-dcl ( / p f)
  (setq p (vl-filename-mktemp "APLAYOUTS" nil ".dcl"))
  (setq f (open p "w"))
  (if (not f)
    nil
    (progn
      (foreach ln
        (list
          "APLAYOUTS : dialog {"
          "    label = \"Layout manager\";"
          "    : list_box {"
          "        key = \"lst\";"
          "        label = \"Layouts  (Ctrl-click / Shift-click to pick several):\";"
          "        multiple_select = true;"
          "        width = 48;"
          "        height = 16;"
          "    }"
          "    : text { key = \"count\"; label = \"\"; }"
          "    : row {"
          "        : button { key = \"all\";  label = \"Select &all\";      fixed_width = true; }"
          "        : button { key = \"none\"; label = \"&Clear selection\"; fixed_width = true; }"
          "        : button { key = \"del\";  label = \"&Delete selected\"; fixed_width = true; }"
          "    }"
          "    : boxed_column {"
          "        label = \"Rename the selected layouts\";"
          "        : row {"
          "            : edit_box { key = \"base\";  label = \"Base name:\";    width = 20; fixed_width = true; }"
          "            : edit_box { key = \"start\"; label = \"Start number:\"; width = 6;  fixed_width = true; }"
          "        }"
          "        : text { key = \"preview\"; label = \"\"; }"
          "        : row {"
          "            : button { key = \"ren\"; label = \"&Rename selected\"; fixed_width = true; }"
          "        }"
          "    }"
          "    : text { key = \"info\"; label = \"\"; }"
          "    spacer;"
          "    ok_only;"
          "}")
        (write-line ln f))
      (close f)
      p)))

;;; --------------------------------------------------------------------------
;;; dialog callbacks
;;;
;;; These read and write lm-data / lm-sel / lm-base / lm-start, which are
;;; locals of c:APLAYOUTS. AutoLISP scoping is dynamic, so a function called
;;; from inside start_dialog sees them - no globals needed.
;;; --------------------------------------------------------------------------

(defun lm:refresh-preview ( / n s base start)
  (setq n     (length lm-sel)
        base  (if lm-base lm-base "")
        start (if (and lm-start (/= lm-start "")) (atoi lm-start) 1))
  (setq s
    (cond
      ((= n 0)     "nothing selected")
      ((= base "") (strcat (itoa n) " selected - type a base name"))
      ((= n 1)     (strcat "-> " base (itoa start) "   (1 layout selected)"))
      (t           (strcat "-> " base (itoa start) " ... " base (itoa (+ start n -1))
                           "   (" (itoa n) " layouts selected)"))))
  (set_tile "preview" s))

(defun lm:fill-list ( / names)
  (setq lm-data (lm:layouts))
  (setq names (mapcar 'car lm-data))
  (start_list "lst")
  (mapcar 'add_list names)
  (end_list)
  (set_tile "count" (strcat "Total: " (itoa (length lm-data)) " layout(s)"))
  (setq lm-sel nil)
  (lm:refresh-preview))

;; push lm-sel back into the list box as a space separated index string
(defun lm:select-in-list ( / s)
  (setq s "")
  (foreach i lm-sel (setq s (if (= s "") (itoa i) (strcat s " " (itoa i)))))
  (set_tile "lst" s))

(defun lm:do-delete ( / n victims)
  (setq victims (mapcar '(lambda (i) (nth i lm-data)) lm-sel))
  (cond
    ((not victims) (set_tile "info" "Nothing selected."))
    ((>= (length victims) (length lm-data))
     (set_tile "info" "AutoCAD needs at least one layout - leave one unselected."))
    (t
     (setq n 0)
     (foreach v victims
       (if (not (vl-catch-all-error-p
                  (vl-catch-all-apply 'vla-Delete (list (cdr v)))))
         (setq n (1+ n))))
     (set_tile "info" (strcat (itoa n) " layout(s) deleted."))
     (lm:fill-list))))

(defun lm:do-rename ( / targets start i tmp n newname)
  (setq targets (mapcar '(lambda (i) (nth i lm-data)) lm-sel))
  (cond
    ((not targets) (set_tile "info" "Nothing selected."))
    ((or (not lm-base) (= lm-base "")) (set_tile "info" "Type a base name first."))
    (t
     (setq start (if (and lm-start (/= lm-start "")) (atoi lm-start) 1))
     ;; pass 1 - park everything on a name nothing else can be using, so
     ;; renaming Lay1 -> Lay2 cannot collide with an existing Lay2
     (setq i 0)
     (foreach tg targets
       (setq tmp (strcat "~LAYMAN_TMP_" (itoa i)))
       (vl-catch-all-apply 'vla-put-Name (list (cdr tg) tmp))
       (setq i (1+ i)))
     ;; pass 2 - the real names
     (setq i 0 n 0)
     (foreach tg targets
       (setq newname (strcat lm-base (itoa (+ start i))))
       (if (vl-catch-all-error-p
             (vl-catch-all-apply 'vla-put-Name (list (cdr tg) newname)))
         ;; refused (taken by a layout we did not touch) - restore the
         ;; original name rather than leaving ~LAYMAN_TMP_x on the tab
         (vl-catch-all-apply 'vla-put-Name (list (cdr tg) (car tg)))
         (setq n (1+ n)))
       (setq i (1+ i)))
     (set_tile "info" (strcat (itoa n) " of " (itoa (length targets))
                              " layout(s) renamed."))
     (lm:fill-list))))

;;; --------------------------------------------------------------------------
;;; command
;;; --------------------------------------------------------------------------

(defun c:APLAYOUTS ( / p id res lm-data lm-sel lm-base lm-start)
  (setq p (lm:write-dcl))
  (if (not p)
    (princ "\nCould not create the dialog file.")
    (progn
      (setq id (load_dialog p))
      (if (or (not id) (< id 0) (not (new_dialog "APLAYOUTS" id)))
        (progn
          (if (and id (>= id 0)) (unload_dialog id))
          (vl-file-delete p)
          ;; no dialog available - at least answer the original question
          (princ (strcat "\nThis drawing has " (itoa (length (layoutlist)))
                         " layout(s):"))
          (foreach nm (layoutlist) (princ (strcat "\n  " nm))))
        (progn
          (setq lm-base  (getcfg "AppData/APLAYOUTS/base")
                lm-start (getcfg "AppData/APLAYOUTS/start"))
          (if (or (not lm-base)  (= lm-base  "")) (setq lm-base  "Lay"))
          (if (or (not lm-start) (= lm-start "")) (setq lm-start "1"))

          (lm:fill-list)
          (set_tile "base"  lm-base)
          (set_tile "start" lm-start)
          (set_tile "info"  "Pick layouts above, then delete or rename them.")

          (action_tile "lst"   "(setq lm-sel (lm:parse-sel $value)) (lm:refresh-preview)")
          (action_tile "base"  "(setq lm-base $value)  (lm:refresh-preview)")
          (action_tile "start" "(setq lm-start $value) (lm:refresh-preview)")
          (action_tile "del"   "(lm:do-delete)")
          (action_tile "ren"   "(lm:do-rename)")
          (action_tile "all"
            "(setq lm-sel (lm:seq (length lm-data))) (lm:select-in-list) (lm:refresh-preview)")
          (action_tile "none"
            "(setq lm-sel nil) (set_tile \"lst\" \"\") (lm:refresh-preview)")

          (setq res (start_dialog))
          (unload_dialog id)
          (vl-file-delete p)

          (setcfg "AppData/APLAYOUTS/base"  lm-base)
          (setcfg "AppData/APLAYOUTS/start" lm-start)
          (princ (strcat "\nThis drawing now has " (itoa (length (layoutlist)))
                         " layout(s)."))))))
  (princ))

;; Alias APLAYOUTSOLD removed - it existed only because the old file was
;; called totallayouts.lsp and the command was named after the file.

;;; --------------------------------------------------------------------------
;;; remove the old background reactor if a previous version installed one
;;; --------------------------------------------------------------------------
(if (vlr-reactors :vlr-command-reactor)
  (foreach r (cdar (vlr-reactors :vlr-command-reactor))
    (if (member 'totalLayoutsReactor (mapcar 'cdr (vlr-reactions r)))
      (progn
        (vlr-remove r)
        (princ "\nOld totallayouts background reactor removed.")))))

(princ)

(princ "\nAPLAYOUTS loaded - type APLAYOUTS to run.")
(princ)
