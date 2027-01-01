;; =========================================================================
;;
;; APPURGE - clear attribute values by tag mask
;;
;;   Asks for a tag mask (wildcard, e.g. MARK*) and clears the value of
;;   every attribute in the drawing whose tag matches it. Several masks
;;   can be given with commas: MARK*,REV*. Works on any drawing and
;;   any tag naming convention.
;;
;;  (C) Artem Ponomarev, 2026
;;  AutoCAD 2010 and newer.
;; =========================================================================

;; a tag never contains spaces, so spaces in the mask (after a comma) are
;; typing, not part of the mask: "MARK*, REV*" works like "MARK*,REV*"
(defun appurge:nospace (s / out i c)
  (setq out "" i 1)
  (while (<= i (strlen s))
    (setq c (substr s i 1))
    (if (/= c " ") (setq out (strcat out c)))
    (setq i (1+ i)))
  out)

;; clears every attribute whose tag matches the mask, returns how many
(defun appurge:clear (mask / ss n i ent obj att n-cleared)
  (vl-load-com)
  (setq n-cleared 0)
  (setq ss (ssget "X" '((0 . "INSERT") (66 . 1))))
  (if ss
    (progn
      (setq n (sslength ss) i 0)
      (repeat n
        (setq ent (ssname ss i))
        (setq obj (vlax-ename->vla-object ent))
        (if (= (vla-get-hasattributes obj) :vlax-true)
          (foreach att (vlax-safearray->list (vlax-variant-value (vla-getattributes obj)))
            (if (wcmatch (strcase (vla-get-tagstring att)) (strcase mask))
              (progn
                (vla-put-textstring att "")
                (setq n-cleared (1+ n-cleared))
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  n-cleared)

(defun c:APPURGE ( / mask n-cleared)
  (setq mask (appurge:nospace
               (getstring T "\nAttribute TAG mask to clear (e.g. MARK*,REV*): ")))
  (if (= mask "")
    (princ "\nCancelled - no mask given.")
    (progn
      (setq n-cleared (appurge:clear mask))
      (princ (strcat "\nCleared " (itoa n-cleared) " attribute(s) matching \"" mask "\"."))
    )
  )
  (princ)
)
(princ)

(princ "\nAPPURGE loaded - type APPURGE to run.")
(princ)
