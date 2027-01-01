;; =========================================================================
;;
;;  APCOTX - copy a text value from one object onto others
;;
;;  Pick a source, then keep picking targets: each one takes the source's
;;  text. Enter stops. Works between any of these, in any combination:
;;
;;      TEXT   MTEXT   ATTRIBUTE (inside a block)   DIMENSION
;;
;;  Underlining of the TARGET is preserved. If the target text started
;;  with the underline prefix, the new value keeps it - the content is
;;  replaced, the formatting of the place it lands in is not.
;;
;;  A dimension takes the value as a text override; its measured value
;;  stays underneath and comes back if the override is cleared.
;;
;;  The whole run is one undo step: a single U puts everything back.
;;
;;  (C) Artem Ponomarev, 2026
;;  AutoCAD 2010 and newer.
;; =========================================================================

(vl-load-com)

(setq COTX-UL "%%u")

;;; ------------------------------------------------------------------------
;;; picking
;;; ------------------------------------------------------------------------

;; Picking an object that may be nested.
;;
;; Two traps here, both found the hard way:
;;
;;  - a DIMENSION cannot be picked directly. Its geometry lives in an
;;    anonymous block (*D1), so the click returns a LINE or an MTEXT from
;;    inside it. The dimension itself sits in the CONTAINER list, the
;;    fourth element of the nentsel result;
;;
;;  - therefore containers must be examined BEFORE the type of the picked
;;    object. Clicking dimension text otherwise returns an innocent-looking
;;    MTEXT, the copy appears to work, and the value silently comes from
;;    the wrong place.
;;
;; An attribute is the opposite case: there the container is the INSERT,
;; and we want the ATTRIB itself. So the container is only taken when it
;; is a DIMENSION.
(defun cotx:pick (msg / r e cont typ)
  (setq r (nentsel msg))
  (if (null r)
    nil
    (progn
      (setq e (car r))
      (if (= 4 (length r))
        (foreach c (last r)
          (if (= "DIMENSION" (cdr (assoc 0 (entget c))))
            (setq e c))))
      (setq typ (cdr (assoc 0 (entget e))))
      (if (member typ '("TEXT" "MTEXT" "ATTRIB" "DIMENSION"))
        e
        (progn
          (princ (strcat "\n  " typ " carries no text - skipped."))
          'skip)))))

;;; ------------------------------------------------------------------------
;;; reading and writing the value
;;; ------------------------------------------------------------------------

(defun cotx:type (e) (cdr (assoc 0 (entget e))))

;; What the object says.
;; For a dimension the override is what the user typed; when it is empty
;; the dimension shows its measurement, so that is what gets copied.
(defun cotx:get (e / obj typ v)
  (setq typ (cotx:type e)
        obj (vlax-ename->vla-object e))
  (if (= typ "DIMENSION")
    (progn
      (setq v (vl-catch-all-apply 'vla-get-TextOverride (list obj)))
      (if (or (vl-catch-all-error-p v) (= v ""))
        (progn
          (setq v (vl-catch-all-apply 'vla-get-Measurement (list obj)))
          (if (vl-catch-all-error-p v) "" (rtos v 2 2)))
        v))
    (progn
      (setq v (vl-catch-all-apply 'vla-get-TextString (list obj)))
      (if (vl-catch-all-error-p v) "" v))))

;; Does the value start with the underline prefix?
(defun cotx:underlined-p (s)
  (and (= (type s) 'STR)
       (>= (strlen s) 3)
       (= (strcase (substr s 1 3)) (strcase COTX-UL))))

(defun cotx:strip-ul (s)
  (if (cotx:underlined-p s) (substr s 4) s))

;; Write, keeping the TARGET's own underlining.
(defun cotx:put (e val / obj typ old out r)
  (setq typ (cotx:type e)
        obj (vlax-ename->vla-object e)
        old (cotx:get e))
  (setq out (cotx:strip-ul val))
  (if (cotx:underlined-p old) (setq out (strcat COTX-UL out)))
  (setq r (if (= typ "DIMENSION")
            (vl-catch-all-apply 'vla-put-TextOverride (list obj out))
            (vl-catch-all-apply 'vla-put-TextString (list obj out))))
  (if (vl-catch-all-error-p r)
    (progn (princ (strcat "\n  could not write: "
                          (vl-catch-all-error-message r)))
           nil)
    (progn (vla-Update obj) t)))

;;; ------------------------------------------------------------------------
;;; the command
;;; ------------------------------------------------------------------------

(defun c:APCOTX ( / doc src val tgt n)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))

  ;; initget 1 on the FIRST prompt: a stray Return left over from an
  ;; earlier command would otherwise end this one before it starts, and
  ;; the symptom - "nothing happens" - points nowhere useful.
  (initget 1)
  (setq src (cotx:pick "\nPick the text to copy FROM: "))

  (cond
    ((or (null src) (= src 'skip))
     (princ "\nNothing picked."))

    (t
     (setq val (cotx:get src))
     (if (= val "")
       (princ "\nThat object has no text to copy.")
       (progn
         (princ (strcat "\nCopying: \"" val "\""))
         (vla-StartUndoMark doc)
         (setq n 0)
         (while
           (progn
             (setq tgt (cotx:pick "\nPick a target (Enter to finish): "))
             (cond
               ((null tgt) nil)                  ; Enter - done
               ((= tgt 'skip) t)                 ; wrong type - keep asking
               ((eq tgt src)
                (princ "\n  that is the source itself - skipped.") t)
               (t (if (cotx:put tgt val) (setq n (1+ n))) t)))
           )
         (vla-EndUndoMark doc)
         (princ (strcat "\nDone - " (itoa n) " object(s) updated."))
         (if (> n 0)
           (princ "\n  All of it is one undo step."))))))
  (princ))

(princ "\nAPCOTX loaded - type APCOTX to run.")
(princ)
