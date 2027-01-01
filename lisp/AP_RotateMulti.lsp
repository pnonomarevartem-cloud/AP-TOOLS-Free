;; =========================================================================
;;
;;  APROTMULT - rotate many objects, each around its OWN point
;;
;;  Plain ROTATE turns a selection around one shared point, so the objects
;;  swing like spokes of a wheel and change position. This command turns
;;  every object ON THE SPOT: each keeps where it is and only changes
;;  the angle it is drawn at.
;;
;;  Typical use: a plan full of markers that all need to face another way.
;;
;;  The point an object turns around:
;;    block, text, attribute, mtext   its insertion point
;;    circle, arc, ellipse            its centre
;;    anything else                   centre of its bounding box
;;
;;  The angle is asked in degrees, counter-clockwise, and remembered
;;  between runs. Objects on locked layers are reported, not skipped
;;  silently.
;;
;;  (C) Artem Ponomarev, 2026
;;  AutoCAD 2010 and newer.
;; =========================================================================

(vl-load-com)

;;; ------------------------------------------------------------------------
;;; the point each object turns around
;;; ------------------------------------------------------------------------

;; Try a property, return its value as a point list, or nil if the object
;; has no such property. vla-get-* functions are generated from the type
;; library: no property means no function, which surfaces as an error -
;; hence the catch rather than a type check.
(defun armt:prop (obj name / r)
  (setq r (vl-catch-all-apply 'vlax-get-property (list obj name)))
  (if (vl-catch-all-error-p r)
    nil
    (vl-catch-all-apply 'vlax-safearray->list
                        (list (vlax-variant-value r)))))

;; Centre of the bounding box - the fallback for geometry that has no
;; point of its own, such as a line or a polyline.
(defun armt:bbox-centre (obj / r mn mx)
  (setq r (vl-catch-all-apply 'vla-GetBoundingBox (list obj 'mn 'mx)))
  (if (vl-catch-all-error-p r)
    nil
    (progn
      (setq mn (vlax-safearray->list mn)
            mx (vlax-safearray->list mx))
      (list (/ (+ (car mn) (car mx)) 2.0)
            (/ (+ (cadr mn) (cadr mx)) 2.0)
            (/ (+ (caddr mn) (caddr mx)) 2.0)))))

;; For JUSTIFIED text the insertion point is a derived value: AutoCAD
;; computes it from the alignment point and the rendered width of the
;; string. Turning such text around group 10 moves it visibly. Group 11,
;; the alignment point, is the one that governs - so it is tried first
;; whenever the object is justified.
(defun armt:text-point (obj / al p)
  (setq al (vl-catch-all-apply 'vlax-get-property (list obj 'Alignment)))
  (if (or (vl-catch-all-error-p al) (= al 0))
    nil
    (armt:prop obj 'TextAlignmentPoint)))

(defun armt:basept (obj / p)
  (cond
    ((setq p (armt:text-point obj)) p)
    ((setq p (armt:prop obj 'InsertionPoint)) p)
    ((setq p (armt:prop obj 'Center)) p)
    ((setq p (armt:bbox-centre obj)) p)
    (t nil)))

;;; ------------------------------------------------------------------------
;;; asking for the angle
;;; ------------------------------------------------------------------------

(defun armt:ask-angle ( / last a)
  (setq last (getcfg "AppData/APROTMULT/angle"))
  (if (or (null last) (= last "")) (setq last "90"))
  (initget 128)
  (setq a (getreal (strcat "\nRotation angle in degrees <" last ">: ")))
  (if (null a) (setq a (atof last)))
  (setcfg "AppData/APROTMULT/angle" (rtos a 2 4))
  a)

;;; ------------------------------------------------------------------------
;;; the command
;;; ------------------------------------------------------------------------

(defun c:APROTMULT ( / ss deg rad i obj p r done fail nopt)
  (princ "\nSelect the objects to rotate in place")
  (setq ss (ssget))
  (if (null ss)
    (princ "\nNothing selected.")
    (progn
      (setq deg (armt:ask-angle)
            rad (* pi (/ deg 180.0))
            i 0 done 0 fail 0 nopt 0)

      (while (< i (sslength ss))
        (setq obj (vlax-ename->vla-object (ssname ss i))
              p   (armt:basept obj))
        (cond
          ((null p) (setq nopt (1+ nopt)))
          (t
           (setq r (vl-catch-all-apply
                     'vla-Rotate (list obj (vlax-3d-point p) rad)))
           (if (vl-catch-all-error-p r)
             (setq fail (1+ fail))
             (setq done (1+ done)))))
        (setq i (1+ i)))

      (princ (strcat "\nRotated " (itoa done) " object(s) by "
                     (rtos deg 2 2) " degrees, each around its own point."))
      (if (> fail 0)
        (princ (strcat "\n  " (itoa fail)
                       " could not be rotated - locked layer, most likely.")))
      (if (> nopt 0)
        (princ (strcat "\n  " (itoa nopt)
                       " had no usable base point and were left alone.")))))
  (princ))

(princ "\nAPROTMULT loaded - type APROTMULT to run.")
(princ)
