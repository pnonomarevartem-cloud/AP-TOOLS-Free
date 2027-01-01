;; =========================================================================
;;
;; APSLA - smart leader with automatic text fitting
;;
;;   Draws a leader and fits the note to it. Arrow size and leader type
;;   are written to the OBJECT, not to the drawing's dimension style, so
;;   your drawing settings stay untouched.
;;
;;  (C) Artem Ponomarev, 2026
;;  AutoCAD 2010 and newer.
;; =========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; settings
;;; --------------------------------------------------------------------------

(defun sla:get (key dflt / v)
  (setq v (getcfg (strcat "AppData/APSLA/" key)))
  (if (or (not v) (= v "")) dflt v))

(defun sla:set (key val) (setcfg (strcat "AppData/APSLA/" key) val))

;;; --------------------------------------------------------------------------
;;; the counter
;;; --------------------------------------------------------------------------

;; Letters Russian drawing practice does not use for node marks.
;;
;; v5 - 26.10.2026. TWO ENCODINGS, AND THE OLD LIST WAS THE WRONG ONE.
;;
;; AutoCAD 2021 and newer run AutoLISP in Unicode. Measured on 2022:
;;     (ascii "A" russian) = 1040      (ascii "YA") = 1071
;;     (chr 192) = "\U+00C0"           - not a russian letter at all
;; The old code tested for 192..223 (cp1251), so on a modern AutoCAD the
;; cyrillic branch NEVER matched: the counter was handed back unchanged and
;; letter numbering silently did nothing. Latin A->B->C kept working, which
;; is why the bug looked like "letters just don't work for me".
;;
;; Both ranges are kept so the file still behaves on an older build.
;;   cp1251 :  168 YO   199 Z   201 IY   206 O   213 H   218 HARD  219 Y   220 SOFT
;;   unicode: 1025 YO  1047 Z  1049 IY  1054 O  1061 H  1066 HARD 1067 Y  1068 SOFT
;;   lowercase unicode is the uppercase code + 32, except YO: 1105
(setq SLA-GOST-SKIP
  (list  168  199  201  206  213  218  219  220          ; cp1251 uppercase
         200  231  233  238  245  250  251  252          ; cp1251 lowercase
        1025 1047 1049 1054 1061 1066 1067 1068          ; unicode uppercase
        1105 1079 1081 1086 1093 1098 1099 1100))        ; unicode lowercase

;; v6 - text style is now chosen in the dialog instead of being whatever the
;; drawing happened to have current. Before this the leader text silently
;; inherited TEXTSTYLE, so forgetting to switch it gave Standard where a
;; GOST style was wanted - and nothing warned about it.
;;
;; Styles are read from the drawing's own table, so the list is always this
;; drawing's styles and never an invented one. Shape files (vertical text
;; definitions used by SHX fonts) are skipped: they are not usable for text.
(defun sla:styles ( / d out n)
  (setq out '() d (tblnext "STYLE" T))
  (while d
    (setq n (cdr (assoc 2 d)))
    ;; bit 1 of group 70 marks a shape file, not a text style
    (if (and n (/= n "") (zerop (logand 1 (cdr (assoc 70 d)))))
      (setq out (cons n out)))
    (setq d (tblnext "STYLE")))
  (vl-sort out '(lambda (a b) (< (strcase a) (strcase b)))))

;; index of s in lst, or 0
(defun sla:idx (s lst / i n found)
  (setq i 0 n 0 found 0)
  (foreach x lst
    (if (= (strcase x) (strcase s)) (setq found i))
    (setq i (1+ i)))
  found)

(defun sla:digits-p (s / i n ok)
  (setq i 1 n (strlen s) ok (> n 0))
  (while (<= i n)
    (if (not (wcmatch (substr s i 1) "#")) (setq ok nil))
    (setq i (1+ i)))
  ok)

;; "01" -> "02" ; "9" -> "10" ; keeps the original width when it still fits
(defun sla:next-number (s / width v out)
  (setq width (strlen s)
        v     (itoa (1+ (atoi s)))
        out   v)
  (while (< (strlen out) width) (setq out (strcat "0" out)))
  out)

;; next letter after the LAST character of s, keeping any prefix intact
(defun sla:next-letter (s gost / n last code lo hi)
  (setq n    (strlen s)
        last (substr s n 1)
        code (ascii last))
  (cond
    ((and (>= code 65) (<= code 90))   (setq lo 65  hi 90))   ; A-Z
    ((and (>= code 97) (<= code 122))  (setq lo 97  hi 122))  ; a-z
    ((and (>= code 192) (<= code 223)) (setq lo 192  hi 223))  ; cyrillic caps, cp1251
    ((and (>= code 224) (<= code 255)) (setq lo 224  hi 255))  ; cyrillic small, cp1251
    ((and (>= code 1040)(<= code 1071))(setq lo 1040 hi 1071)) ; cyrillic caps, unicode
    ((and (>= code 1072)(<= code 1103))(setq lo 1072 hi 1103)) ; cyrillic small, unicode
    ((= code 1025) (setq lo 1040 hi 1071 code 1039))           ; YO -> treat as before A
    ((= code 1105) (setq lo 1072 hi 1103 code 1071))           ; yo -> treat as before a
    (t (setq lo nil)))
  (if (not lo)
    s                                   ; not a letter we recognise: unchanged
    (progn
      (setq code (1+ code))
      (if (> code hi) (setq code lo))
      (if gost
        (while (member code SLA-GOST-SKIP)
          (setq code (1+ code))
          (if (> code hi) (setq code lo))))
      (strcat (substr s 1 (1- n)) (chr code)))))

(defun sla:next (s gost)
  (cond
    ((or (not s) (= s "")) s)
    ((sla:digits-p s) (sla:next-number s))
    (t (sla:next-letter s gost))))

;;; --------------------------------------------------------------------------
;;; the dialog
;;; --------------------------------------------------------------------------

(defun sla:write-dcl ( / p f)
  (setq p (vl-filename-mktemp "APSLA" nil ".dcl"))
  (setq f (open p "w"))
  (if (not f)
    nil
    (progn
      (foreach ln
        (list
          "APSLA : dialog {"
          "    label = \"Smart leader\";"
          "    : boxed_column {"
          "        label = \"Lines - tick the one that is active now\";"
          "        : row {"
          "            : toggle   { key = \"u1\"; label = \"1:\"; }"
          "            : edit_box { key = \"p1\"; width = 28; fixed_width = true; }"
          "            : edit_box { key = \"c1\"; label = \"counter:\"; width = 8; fixed_width = true; }"
          "        }"
          "        : row {"
          "            : toggle   { key = \"u2\"; label = \"2:\"; }"
          "            : edit_box { key = \"p2\"; width = 28; fixed_width = true; }"
          "            : edit_box { key = \"c2\"; label = \"counter:\"; width = 8; fixed_width = true; }"
          "        }"
          "        : row {"
          "            : toggle   { key = \"u3\"; label = \"3:\"; }"
          "            : edit_box { key = \"p3\"; width = 28; fixed_width = true; }"
          "            : edit_box { key = \"c3\"; label = \"counter:\"; width = 8; fixed_width = true; }"
          "        }"
          "    }"
          "    : toggle { key = \"usecount\"; label = \"&Count up after every leader\"; }"
          "    : toggle { key = \"gost\";     label = \"skip the letters Russian standards do not use for node marks\"; }"
          "    : row {"
          "        : edit_box { key = \"tsize\"; label = \"Text height:\"; width = 10; fixed_width = true; }"
          "        : edit_box { key = \"asize\"; label = \"Arrow size:\";  width = 10; fixed_width = true; }"
          "    }"
          "    : popup_list { key = \"tstyle\"; label = \"Text style:\"; width = 30; fixed_width = true; }"
          "    : text { key = \"preview\"; label = \"\"; }"
          "    spacer;"
          "    ok_cancel;"
          "}")
        (write-line ln f))
      (close f)
      p)))

;; DCL has no way to make toggles mutually exclusive, and a radio_button is
;; only exclusive inside a radio_column - which cannot hold the edit boxes
;; that have to sit on the same row. So the three ticks are plain toggles and
;; the exclusivity is done here: ticking one clears the other two.
;; Untick-everything is not allowed - one line is always active.
(defun sla:pick (which)
  (setq sla-line which)
  (foreach k '("u1" "u2" "u3")
    (set_tile k (if (= k which) "1" "0")))
  (sla:refresh))

(defun sla:pre ( ) (cond ((= sla-line "u3") sla-p3) ((= sla-line "u2") sla-p2) (sla-p1)))
(defun sla:cnt ( ) (cond ((= sla-line "u3") sla-c3) ((= sla-line "u2") sla-c2) (sla-c1)))

;; live preview of the first four leaders
(defun sla:refresh ( / pre cnt s i txt gost)
  (setq pre  (sla:pre)
        cnt  (sla:cnt)
        gost (= sla-gost "1"))
  (if (/= sla-count "1")
    (set_tile "preview" (strcat "-> " pre cnt "   (counter off - every leader the same)"))
    (progn
      (setq s cnt txt "" i 0)
      (repeat 4
        (setq txt (strcat txt (if (= txt "") "" ",  ") pre s))
        (setq s (sla:next s gost))
        (setq i (1+ i)))
      (set_tile "preview" (strcat "-> " txt ",  ...")))))

;; returns (prefix counter countup? gost? textheight arrowsize activekey) or nil
(defun sla:dialog ( / p id res sla-p1 sla-c1 sla-p2 sla-c2 sla-p3 sla-c3
                      sla-line sla-count sla-gost sla-t sla-a
                      sla-styles sla-sty sla-si)
  (setq p (sla:write-dcl))
  (if (not p)
    nil
    (progn
      (setq id (load_dialog p))
      (if (or (not id) (< id 0) (not (new_dialog "APSLA" id)))
        (progn (if (and id (>= id 0)) (unload_dialog id))
               (vl-file-delete p)
               nil)
        (progn
          (setq sla-p1    (sla:get "p1" "Note #")
                sla-c1    (sla:get "c1" "1")
                sla-p2    (sla:get "p2" "")
                sla-c2    (sla:get "c2" "1")
                sla-p3    (sla:get "p3" "")
                sla-c3    (sla:get "c3" "1")
                sla-line  (sla:get "line" "u1")
                sla-count (sla:get "count" "1")
                sla-gost  (sla:get "gost" "1")
                sla-t     (sla:get "tsize" (rtos (getvar "TEXTSIZE") 2 2))
                sla-a     (sla:get "asize" (rtos (getvar "DIMASZ") 2 2)))
          (if (not (member sla-line '("u1" "u2" "u3"))) (setq sla-line "u1"))

          ;; style list: remembered choice first, but only if it still exists
          ;; in THIS drawing - otherwise fall back to the current TEXTSTYLE.
          (setq sla-styles (sla:styles)
                sla-sty    (sla:get "tstyle" (getvar "TEXTSTYLE")))
          (if (not (member (strcase sla-sty)
                           (mapcar 'strcase sla-styles)))
            (setq sla-sty (getvar "TEXTSTYLE")))
          (setq sla-si (sla:idx sla-sty sla-styles))
          (start_list "tstyle")
          (mapcar 'add_list sla-styles)
          (end_list)
          (set_tile "tstyle" (itoa sla-si))

          (set_tile "p1" sla-p1) (set_tile "c1" sla-c1)
          (set_tile "p2" sla-p2) (set_tile "c2" sla-c2)
          (set_tile "p3" sla-p3) (set_tile "c3" sla-c3)
          (set_tile "usecount" sla-count)
          (set_tile "gost" sla-gost)
          (set_tile "tsize" sla-t) (set_tile "asize" sla-a)
          (sla:pick sla-line)

          (action_tile "p1"       "(setq sla-p1 $value)   (sla:refresh)")
          (action_tile "c1"       "(setq sla-c1 $value)   (sla:refresh)")
          (action_tile "p2"       "(setq sla-p2 $value)   (sla:refresh)")
          (action_tile "c2"       "(setq sla-c2 $value)   (sla:refresh)")
          (action_tile "p3"       "(setq sla-p3 $value)   (sla:refresh)")
          (action_tile "c3"       "(setq sla-c3 $value)   (sla:refresh)")
          (action_tile "u1"       "(sla:pick \"u1\")")
          (action_tile "u2"       "(sla:pick \"u2\")")
          (action_tile "u3"       "(sla:pick \"u3\")")
          (action_tile "usecount" "(setq sla-count $value)(sla:refresh)")
          (action_tile "gost"     "(setq sla-gost $value) (sla:refresh)")
          (action_tile "tsize"    "(setq sla-t $value)")
          (action_tile "asize"    "(setq sla-a $value)")
          (action_tile "tstyle"   "(setq sla-si (atoi $value) sla-sty (nth sla-si sla-styles))")

          (setq res (start_dialog))
          (unload_dialog id)
          (vl-file-delete p)

          (if (/= res 1)
            nil
            (progn
              (sla:set "p1" sla-p1) (sla:set "c1" sla-c1)
              (sla:set "p2" sla-p2) (sla:set "c2" sla-c2)
              (sla:set "p3" sla-p3) (sla:set "c3" sla-c3)
              (sla:set "line" sla-line) (sla:set "count" sla-count)
              (sla:set "gost" sla-gost)
              (sla:set "tsize" sla-t) (sla:set "asize" sla-a)
              (sla:set "tstyle" sla-sty)
              (list (sla:pre)
                    (sla:cnt)
                    (= sla-count "1")
                    (= sla-gost "1")
                    (atof sla-t)
                    (atof sla-a)
                    sla-line
                    sla-sty))))))))

;;; --------------------------------------------------------------------------
;;; drawing one leader
;;; --------------------------------------------------------------------------

;; acLeaderType: 0 line/no arrow, 1 line/arrow, 2 spline/no arrow, 3 spline/arrow
;; acAttachmentPoint: 1 top-left ... 3 top-right
;; v3 - the arrow size and the spline, both caused by the same mistake.
;;
;; Reported: draws a spline by default, Line with arrow was wanted;
;; and the arrow Size does not change either.
;;
;; Both come from leaning on the DIMENSION STYLE instead of the object. The
;; old code set the system variable DIMASZ before drawing and restored it
;; afterwards. But a Leader follows its dimension style LIVE - it does not
;; freeze the value at creation. So restoring DIMASZ at the end of the
;; command put every arrow back to the old size, which is exactly what
;; "the size does not change" looks like from the outside.
;;
;; The arrow SIZE part of that was right: ArrowheadSize is a real per-object
;; property and setting it works.
;;
;; v4 - 26.10.2026. THE SPLINE EXPLANATION ABOVE WAS WRONG, and the fix for
;; it never worked. Measured on a live drawing:
;;
;;   1. AddLeader with type 1 produces (71 . 0) (72 . 1) - that is SPLINE,
;;      NO ARROW. Exactly the reported symptom.
;;   2. vla-put-Type afterwards returns WITHOUT ERROR and changes nothing:
;;      the groups stay (71 . 0) (72 . 1). A silent no-op, so nobody noticed.
;;   3. The dimension style has nothing to do with it - after REGENALL the
;;      groups keep whatever they were created with.
;;
;; The real meaning of the AddLeader argument, measured by running all four:
;;
;;      arg 0 -> (71 0) (72 0)   line,   no arrow
;;      arg 1 -> (71 0) (72 1)   SPLINE, no arrow      <- what we passed
;;      arg 2 -> (71 1) (72 0)   LINE,   WITH ARROW    <- what we need
;;      arg 3 -> (71 1) (72 1)   spline, with arrow
;;
;; So bit 0 is "spline" and bit 1 is "arrow", which is NOT what the
;; acLeaderType names suggest (acLineWithArrow = 1). The documented enum and
;; the observed behaviour disagree; the measurement wins.
;;
;; Fix: pass 2, and additionally force groups 71/72 with entmod, because
;; vla-put-Type cannot be relied on at all.
;;
;; Lesson worth more than the fix: v3 claimed this was solved and only ever
;; verified that the file LOADS. "the command is defined" is not "the command
;; does what it promises".
(defun sla:place (space tip landing str height asize style / arr txt ldr en ed)
  (setq arr (vlax-make-safearray vlax-vbDouble '(0 . 5)))
  (vlax-safearray-fill arr
    (list (car tip)     (cadr tip)     0.0
          (car landing) (cadr landing) 0.0))
  (setq txt (vla-AddMText space (vlax-3d-point (list (car landing) (cadr landing) 0.0))
                          0.0 str))
  ;; style BEFORE height: a style with a fixed height would otherwise
  ;; overwrite the height we just set
  (if (and style (/= style ""))
    (vl-catch-all-apply 'vla-put-StyleName (list txt style)))
  (vla-put-Height txt height)
  ;; text pointing back over the leader looks wrong - flip the anchor instead
  (vla-put-AttachmentPoint txt (if (< (car landing) (car tip)) 3 1))
  (vla-put-InsertionPoint txt
    (vlax-3d-point (list (car landing) (cadr landing) 0.0)))
  ;; 2, not 1 - see the measured table above
  (setq ldr (vla-AddLeader space arr txt 2))
  ;; belt and braces: force the DXF groups, because vla-put-Type is a no-op
  (setq en (vlax-vla-object->ename ldr) ed (entget en))
  (if (/= 1 (cdr (assoc 71 ed)))
    (setq ed (subst (cons 71 1) (assoc 71 ed) ed)))
  (if (/= 0 (cdr (assoc 72 ed)))
    (setq ed (subst (cons 72 0) (assoc 72 ed) ed)))
  (vl-catch-all-apply 'entmod (list ed))
  (entupd en)
  ;; this one IS a real per-object property and does work
  (if (> asize 0.0)
    (vl-catch-all-apply 'vla-put-ArrowheadSize (list ldr asize)))
  ldr)

;;; --------------------------------------------------------------------------
;;; command
;;; --------------------------------------------------------------------------

;; v3 - WHY THE COMMAND ENDED BEFORE YOU COULD DRAW ANYTHING
;;
;; Reported log:
;;     [tect4]  arrow point [Enter = finish]:
;;     0 leader(s) placed.
;;
;; getpoint came back empty on the very first call, so the loop ended
;; immediately. An empty answer here means "Enter was pressed" - and nobody
;; pressed it. It was left over from dismissing the dialog: closing a modal
;; DCL window with the keyboard can push that Return through to the next
;; prompt, and the next prompt was this one.
;;
;; The cure is not to guess where the Return came from but to stop treating
;; an empty FIRST answer as "finished": (initget 1) rejects null input, so a
;; stray Return makes AutoCAD say "Point required" and ask again instead of
;; silently quitting. From the second leader on, Enter finishes as before -
;; by then there is nothing stale left in the buffer.
(defun c:APSLA ( / *error* cfg prefix counter countup gost height asize
                 active tstyle doc space tip landing placed first)

  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat "\nAPSLA stopped: " msg)))
    (princ))

  (setq cfg (sla:dialog))
  (if (not cfg)
    (princ "\nCancelled.")
    (progn
      (setq prefix  (nth 0 cfg)
            counter (nth 1 cfg)
            countup (nth 2 cfg)
            gost    (nth 3 cfg)
            height  (nth 4 cfg)
            asize   (nth 5 cfg)
            active  (nth 6 cfg)
            tstyle  (nth 7 cfg)
            placed  0
            first   T)

      (if (<= height 0.0) (setq height (getvar "TEXTSIZE")))

      (setq doc   (vla-get-ActiveDocument (vlax-get-acad-object))
            space (vla-get-Block (vla-get-ActiveLayout doc)))

      (princ "\nPlace leaders. Enter or Esc when finished.")
      (while
        (progn
          ;; first point is compulsory - see the note above
          (if first (initget 1))
          (setq tip (getpoint (strcat "\n[" prefix counter "]  arrow point"
                                      (if first ": " " [Enter = finish]: "))))
          (setq first nil)
          (if tip
            (progn
              (setq landing (getpoint tip "\n  text position: "))
              (if landing
                (progn
                  (sla:place space tip landing (strcat prefix counter)
                             height asize tstyle)
                  (setq placed (1+ placed))
                  (if countup (setq counter (sla:next counter gost)))
                  T)
                nil))
            nil)))

      ;; remember where the counter got to, on the line that was active
      (if countup
        (sla:set (cond ((= active "u3") "c3") ((= active "u2") "c2") ("c1"))
                 counter))
      (princ (strcat "\n" (itoa placed) " leader(s) placed."
                     (if countup (strcat " Counter is now at " counter ".") "")))))
  (princ))

(princ)

(princ "\nAPSLA loaded - type APSLA to run.")
(princ)
