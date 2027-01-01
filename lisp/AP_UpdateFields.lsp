;; =========================================================================
;;
;; APFIELDS - update fields across layouts
;;
;;   Native UPDATEFIELD is not limited to the current tab - the SELECTION
;;   is. By hand you can only pick what is on screen, and answering ALL
;;   takes the current space only. This builds the selection across every
;;   tab you choose, so one run covers the whole drawing.
;;
;;   Runs until nothing changes any more: a field can reference an object
;;   whose text is itself a field, and such chains need one pass per level.
;;
;;  (C) Artem Ponomarev, 2026
;;  AutoCAD 2010 and newer.
;; =========================================================================

;; --------------------------------------------------------------------------
;; Repeated field updates may be needed for dependency chains.
;; A block reference selection can update fields inside attributes.
;; Compare attribute-value snapshots to detect convergence.
;; The pass limit is a guard; it does not guarantee all fields converge.
;; --------------------------------------------------------------------------

;; snapshot of every attribute value - the signal we converge on
(defun uaf:snapshot ( / ss i ins e d out)
  (setq out "")
  (if (setq ss (ssget "_X" '((0 . "INSERT") (66 . 1))))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ins (ssname ss i)
              e   (entnext ins))
        (while (and e (= "ATTRIB" (cdr (assoc 0 (setq d (entget e))))))
          (setq out (strcat out (cdr (assoc 1 d)) "\n")
                e   (entnext e)))
        (setq i (1+ i)))))
  out)

;; selection of everything on the given tabs, blocks included
(defun uaf:collect (tabs / ss all i)
  (setq all (ssadd))
  (foreach tb tabs
    (if (setq ss (ssget "_X" (list (cons 410 tb))))
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (ssadd (ssname ss i) all)
          (setq i (1+ i))))))
  all)

(defun c:APFIELDS ( / *error* origtab oldecho scope tabs ss n
                      before after p maxp done)

  (defun *error* (msg)
    (if origtab (setvar "CTAB" origtab))
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
      (princ (strcat "\nAPFIELDS stopped: " msg))
      (princ "\nCancelled."))
    (princ))

  (initget "Model Layouts Both")
  (setq scope (getkword "\nUpdate fields where? [Model/Layouts/Both] <Both>: "))
  (if (not scope) (setq scope "Both"))

  (setq origtab (getvar "CTAB")
        oldecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (setq tabs
    (cond
      ((= scope "Model")   (list "Model"))
      ((= scope "Layouts") (layoutlist))
      (t                   (cons "Model" (layoutlist)))))

  (setq ss (uaf:collect tabs)
        n  (sslength ss))

  (princ (strcat "\nScope: " scope " - " (itoa (length tabs)) " tab(s), "
                 (itoa n) " object(s)."))

  (if (= n 0)
    (princ "\nNothing to update.")
    (progn
      ;; Loop until a pass changes nothing. The cap is a guard against a
      ;; circular reference; this is a limit, not a guarantee of
      ;; the maximum dependency-chain depth.
      (setq maxp 8 p 0 done nil)
      (while (and (not done) (< p maxp))
        (setq before (uaf:snapshot))
        (command "_.updatefield" ss "")
        (setq after (uaf:snapshot)
              p     (1+ p))
        (princ (strcat "\n  pass " (itoa p)
                       (if (= before after) " - nothing changed" " - updated")))
        (if (= before after) (setq done t)))

      (setvar "CTAB" origtab)
      (command "_.REGENALL")

      (if done
        (princ (strcat "\nDone - converged after " (itoa p) " pass(es), "
                       (itoa n) " object(s) on " (itoa (length tabs)) " tab(s)."))
        (princ (strcat "\nSTOPPED at the " (itoa maxp)
                       " pass limit - values were still changing."
                       "\nThat means a field chain deeper than " (itoa maxp)
                       " levels, or a circular reference. Run again,"
                       " and if it never settles the drawing has a loop.")))))

  (setvar "CMDECHO" oldecho)
  (princ))

(princ)

(princ "\nAPFIELDS loaded - type APFIELDS to run.")
(princ)
