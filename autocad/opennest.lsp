;;; ==========================================================================
;;; opennest.lsp  -  OpenNest 2D nesting inside AutoCAD
;;;
;;; Command:  OPENNEST      nest closed outlines onto one or more sheets
;;;           OPENNESTREOPT nest the parts already on sheets again, keep it if better
;;;           OPENNESTEXE   choose (again) where opennest_job.exe is
;;;
;;; How it works: the selected outlines are written to a JSON job file, the
;;; OpenNest solver (opennest_job.exe, built from src/opennest_job) is run on
;;; it, and every placed part is copied, rotated and moved onto its sheet.
;;;
;;; Supported outlines: closed LWPOLYLINE / 2D POLYLINE (arcs allowed),
;;; CIRCLE, ELLIPSE, closed SPLINE - all flat in the WCS XY plane.
;;; A closed outline drawn inside another one is treated as its hole.
;;; Requires AutoCAD for Windows (uses ActiveX / WScript.Shell).
;;; ==========================================================================

(vl-load-com)

(setq *on:regkey* "HKEY_CURRENT_USER\\Software\\OpenNest\\AutoCAD")

;; Remembered answers (reused as defaults on the next run)
(if (not *on:qty*)     (setq *on:qty* 1))
(if (not *on:sheets*)  (setq *on:sheets* 10))
(if (not *on:spacing*) (setq *on:spacing* 0.0))
(if (not *on:margin*)  (setq *on:margin* 0.0))
(if (not *on:rot*)     (setq *on:rot* "Free"))
(if (not *on:quality*) (setq *on:quality* "Normal"))
(if (not *on:wall*)    (setq *on:wall* 120))
(if (not *on:fill*)    (setq *on:fill* "No"))
(if (not *on:block*)   (setq *on:block* "Yes"))
(if (not *on:style*)   (setq *on:style* "Freeform"))
(setq *on:engine* "physics")      ; engine of the next job: "physics" (Freeform) or "rows"

;;; --------------------------------------------------------------------------
;;; Locating opennest_job.exe
;;; --------------------------------------------------------------------------

(defun on:pick-exe (/ p)
  (if (setq p (getfiled "Locate opennest_job.exe" "opennest_job.exe" "exe" 0))
    (progn (vl-registry-write *on:regkey* "JobExe" p) p)))

(defun on:exe-path (/ p)
  (cond
    ((and (setq p (vl-registry-read *on:regkey* "JobExe")) (findfile p)) p)
    ((setq p (findfile "opennest_job.exe"))
     (vl-registry-write *on:regkey* "JobExe" p) p)
    (T (on:pick-exe))))

(defun c:OPENNESTEXE (/ p)
  (if (setq p (on:pick-exe)) (princ (strcat "\nOpenNest solver: " p)))
  (princ))

;;; --------------------------------------------------------------------------
;;; Small helpers
;;; --------------------------------------------------------------------------

(defun on:ss->list (ss / i l)
  (setq i 0)
  (if ss (repeat (sslength ss) (setq l (cons (ssname ss i) l) i (1+ i))))
  (reverse l))

(defun on:num (x) (rtos x 2 8))           ; DIMZIN is forced to 0 while running

(defun on:atof (s / p)                    ; atof that also accepts 1.5e-05
  (setq s (strcase (vl-string-trim " \t\"" s)))
  (if (setq p (vl-string-search "E" s))
    (* (atof (substr s 1 p)) (expt 10.0 (atoi (substr s (+ p 2)))))
    (atof s)))

(defun on:same-pt (a b) (equal (list (car a) (cadr a)) (list (car b) (cadr b)) 1e-9))

;; middle of a box (minx miny maxx maxy)
(defun on:box-mid (b) (list (/ (+ (car b) (caddr b)) 2.0) (/ (+ (cadr b) (cadddr b)) 2.0)))

;; points rotated by a about the origin, then moved by (x y): the solver's transform
(defun on:xform (pts a x y / c s)
  (setq c (cos a) s (sin a))
  (mapcar '(lambda (p) (list (+ (- (* (car p) c) (* (cadr p) s)) x) (+ (* (car p) s) (* (cadr p) c) y)))
          pts))

;; file in AutoCAD's temp folder
(defun on:tmp (name) (strcat (getvar "TEMPPREFIX") name))

;; placements: (part sheet-id sheet-copy tx ty angle sheet), sheet -1 = unplaced
(defun on:placed (pl) (vl-remove-if '(lambda (p) (< (nth 6 p) 0)) pl))
(defun on:unplaced (pl) (vl-remove-if-not '(lambda (p) (< (nth 6 p) 0)) pl))
(defun on:last-sheet (pl / m)             ; highest solver sheet index used, -1 if none
  (setq m -1)
  (foreach p pl (setq m (max m (nth 6 p))))
  m)

;; WCS-flat check: entity normal (DXF 210) must be +Z when present
(defun on:flat-p (e / n)
  (setq n (cdr (assoc 210 (entget e))))
  (or (null n) (equal n '(0.0 0.0 1.0) 1e-9)))

(defun on:closed-p (e / a b)
  (or (vlax-curve-isClosed e)
      (and (setq a (vlax-curve-getStartPoint e))
           (setq b (vlax-curve-getEndPoint e))
           (on:same-pt a b))))

;;; --------------------------------------------------------------------------
;;; Outline -> list of 2D points (WCS)
;;; --------------------------------------------------------------------------

;; Points along distance d0..d1 of curve e, excluding d1, n steps
(defun on:sample (e d0 d1 n / k l p)
  (setq k 0)
  (repeat n
    (if (setq p (vlax-curve-getPointAtDist e (+ d0 (* (- d1 d0) (/ (float k) n)))))
      (setq l (cons p l)))
    (setq k (1+ k)))
  (reverse l))

;; Number of chords for an arc of included angle ang (radians): one per 2.5 deg
(defun on:arc-steps (ang)
  (max 2 (min 144 (fix (+ 0.999 (/ (abs ang) (/ pi 72.0)))))))

(defun on:poly-points (e / o n i b d0 d1 pts)
  (setq o (vlax-ename->vla-object e)
        n (fix (+ 0.5 (vlax-curve-getEndParam e)))
        i 0)
  (repeat n
    (setq b (vla-GetBulge o i))
    (if (equal b 0.0 1e-12)
      (setq pts (cons (vlax-curve-getPointAtParam e i) pts))
      (progn
        (setq d0 (vlax-curve-getDistAtParam e i)
              d1 (vlax-curve-getDistAtParam e (1+ i)))
        (foreach p (on:sample e d0 d1 (on:arc-steps (* 4.0 (atan b))))
          (setq pts (cons p pts)))))
    (setq i (1+ i)))
  (reverse pts))

(defun on:curve-points (e / d c r n rr k l len)
  (if (= (cdr (assoc 0 (setq d (entget e)))) "CIRCLE")
    ;; 32-sided polygon whose edges touch the circle from outside: the nested
    ;; circle can never stick out of it, and the solver stays fast
    (progn
      (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d)) n 32
            rr (/ r (cos (/ pi n))) k 0)
      (repeat n
        (setq l (cons (list (+ (car c) (* rr (cos (/ (* 2.0 pi k) n))))
                            (+ (cadr c) (* rr (sin (/ (* 2.0 pi k) n)))))
                      l)
              k (1+ k)))
      (reverse l))
    (progn
      (setq len (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)))
      (on:sample e 0.0 len 72))))

;; Returns a cleaned ring ((x y) ...) or nil when the entity cannot be used
(defun on:ring (e / typ pts out)
  (setq typ (cdr (assoc 0 (entget e))))
  (cond
    ((not (member typ '("LWPOLYLINE" "POLYLINE" "CIRCLE" "ELLIPSE" "SPLINE"))) nil)
    ((not (on:flat-p e)) nil)
    ((and (= typ "POLYLINE")
          (/= 0 (logand 88 (cdr (assoc 70 (entget e))))))   ; 3D poly / mesh
     nil)
    ((not (on:closed-p e)) nil)
    (T
     (setq pts (if (member typ '("LWPOLYLINE" "POLYLINE"))
                 (on:poly-points e)
                 (on:curve-points e)))
     ;; drop repeated points and the closing duplicate
     (foreach p pts
       (if (or (null out) (not (on:same-pt p (car out))))
         (setq out (cons (list (car p) (cadr p)) out))))
     (setq out (reverse out))
     (if (and (cdr out) (on:same-pt (car out) (last out)))
       (setq out (reverse (cdr (reverse out)))))
     (if (>= (length out) 3) out))))

;;; --------------------------------------------------------------------------
;;; Geometry: area, point in polygon, grouping outlines with their holes
;;; --------------------------------------------------------------------------

(defun on:area (pts / a p q)
  (setq a 0.0 p (last pts))
  (foreach q pts
    (setq a (+ a (- (* (car p) (cadr q)) (* (car q) (cadr p)))) p q))
  (abs (/ a 2.0)))

(defun on:inside-p (pt pts / in p q x y)
  (setq x (car pt) y (cadr pt) in nil p (last pts))
  (foreach q pts
    (if (and (/= (> (cadr p) y) (> (cadr q) y))
             (< x (+ (car p) (/ (* (- (car q) (car p)) (- y (cadr p)))
                                (- (cadr q) (cadr p))))))
      (setq in (not in)))
    (setq p q))
  in)

;; bounding box (minx miny maxx maxy) of a point list
(defun on:bbox (pts / xs ys)
  (setq xs (mapcar 'car pts) ys (mapcar 'cadr pts))
  (list (apply 'min xs) (apply 'min ys) (apply 'max xs) (apply 'max ys)))

;; ring is an axis-aligned rectangle
(defun on:rect-p (ring / b)
  (setq b (on:bbox ring))
  (and (= (length ring) 4)
       (equal (on:area ring) (* (- (caddr b) (car b)) (- (cadddr b) (cadr b)))
              (* 1e-6 (on:area ring)))))

;; box b lies within box a
(defun on:box-in-p (b a)
  (and (>= (car b) (car a)) (>= (cadr b) (cadr a))
       (<= (caddr b) (caddr a)) (<= (cadddr b) (cadddr a))))

;; ring b lies inside ring a (boxes first, then up to 8 of b's vertices)
(defun on:ring-in-p (b a / ok n)
  (if (on:box-in-p (cadddr b) (cadddr a))
    (progn
      (setq ok T n 0)
      (foreach p (cadr b)
        (if (and ok (< n 8)) (setq ok (on:inside-p p (cadr a)) n (1+ n))))
      ok)))

;; items: list of (ename ring area bbox), one per closed outline.
;; Returns groups ((outer-item hole-items member-enames) ...):
;;   outer-item     an outline not inside any other one: the part / sheet
;;   hole-items     outlines directly inside the outer (first level)
;;   member-enames  every entity inside the outer, at any depth: it is
;;                  copied together with the outer (filled in by on:collect)
(defun on:group (items / sorted done depth top groups g)
  (setq sorted (vl-sort items '(lambda (a b) (> (caddr a) (caddr b)))))
  (foreach it sorted
    (setq depth 0 top nil)
    (foreach d done                       ; d = (item depth top-item)
      (if (on:ring-in-p it (car d))
        (progn
          (setq depth (1+ depth))
          (if (= (cadr d) 0) (setq top (car d))))))
    (setq done (cons (list it depth top) done)))
  (setq done (reverse done))
  (foreach d done
    (if (= (cadr d) 0)
      (setq groups
             (cons (list (car d)
                         (mapcar 'car
                                 (vl-remove-if-not
                                   '(lambda (x) (and (= (cadr x) 1) (eq (caddr x) (car d))))
                                   done))
                         (mapcar '(lambda (x) (car (car x)))
                                 (vl-remove-if-not
                                   '(lambda (x) (and (> (cadr x) 0) (eq (caddr x) (car d))))
                                   done)))
                   groups))))
  (reverse groups))

;; WCS bounding box of any entity, or nil
(defun on:ent-box (e / r mn mx)
  (setq r (vl-catch-all-apply 'vla-GetBoundingBox (list (vlax-ename->vla-object e) 'mn 'mx)))
  (if (not (vl-catch-all-error-p r))
    (progn
      (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
      (list (car mn) (cadr mn) (car mx) (cadr mx)))))

;; Groups the selected entities into parts (or sheets). Closed outlines that
;; are inside no other outline become parts; everything inside a part -
;; inner outlines, lines, text, open curves, blocks - becomes part of it.
(defun on:collect (enames / items others r groups box c best lost hits)
  (foreach e enames
    (if (setq r (on:ring e))
      (setq items (cons (list e r (on:area r) (on:bbox r)) items))
      (setq others (cons e others))))
  (setq items (on:merge-crossing (reverse items)))
  (if *on:extras*
    (princ (strcat "\n  " (itoa (length *on:extras*))
                   " set(s) of crossing outlines joined into single parts.")))
  (setq groups (on:group items) lost 0)
  ;; the other outlines of a joined set move with its part
  (setq groups (mapcar '(lambda (g / x mem)
                          (setq mem (apply 'append
                                           (mapcar '(lambda (m / x)
                                                      (if (setq x (assoc m *on:extras*)) x (list m)))
                                                   (caddr g))))
                          (if (setq x (assoc (car (car g)) *on:extras*))
                            (setq mem (append (cdr x) mem)))
                          (list (car g) (cadr g) mem))
                       groups))
  ;; attach the other entities to the smallest part whose outline holds them
  (foreach e others                       ; others is reversed: hits ends up in selection order
    (setq best nil)
    (if (setq box (on:ent-box e))
      (progn
        (setq c (on:box-mid box))
        (foreach g groups
          (if (and (on:box-in-p box (cadddr (car g)))
                   (or (null best) (< (caddr (car g)) (caddr (car best))))
                   (on:inside-p c (cadr (car g))))
            (setq best g)))))
    (if best
      (setq hits (cons (cons best e) hits))
      (setq lost (1+ lost))))
  (if hits
    (setq groups (mapcar '(lambda (g)
                            (list (car g) (cadr g)
                                  (append (caddr g)
                                          (mapcar 'cdr (vl-remove-if-not '(lambda (h) (eq (car h) g)) hits)))))
                         groups)))
  (if (> lost 0)
    (princ (strcat "\n  " (itoa lost) " object(s) ignored (not inside any closed outline).")))
  groups)

;;; ---------- outlines that cross each other: one part ----------

(defun on:cross3 (o a b)
  (- (* (- (car a) (car o)) (- (cadr b) (cadr o))) (* (- (cadr a) (cadr o)) (- (car b) (car o)))))

;; convex hull (fallback outline when the union cannot be built)
(defun on:hull (pts / lower upper)
  (setq pts (vl-sort pts '(lambda (a b) (if (equal (car a) (car b) 1e-12)
                                         (< (cadr a) (cadr b)) (< (car a) (car b))))))
  (foreach p pts
    (while (and (cdr lower) (<= (on:cross3 (cadr lower) (car lower) p) 0.0))
      (setq lower (cdr lower)))
    (setq lower (cons p lower)))
  (foreach p (reverse pts)
    (while (and (cdr upper) (<= (on:cross3 (cadr upper) (car upper) p) 0.0))
      (setq upper (cdr upper)))
    (setq upper (cons p upper)))
  (append (reverse (cdr lower)) (reverse (cdr upper))))

;; points along a curve object from start to end (arcs every 2.5 degrees)
(defun on:obj-points (o / e len n)
  (setq e (vlax-vla-object->ename o)
        len (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)))
  (setq n (cond ((= (vla-get-ObjectName o) "AcDbLine") 1)
                ((= (vla-get-ObjectName o) "AcDbArc")
                 (max 2 (fix (+ 0.999 (/ (vla-get-TotalAngle o) (/ pi 72.0))))))
                (T 16)))
  (append (on:sample e 0.0 len n) (list (vlax-curve-getEndPoint e))))

;; joins point lists end to end into closed loops
(defun on:chain (segs tol / loops ring hit s)
  (while segs
    (setq ring (car segs) segs (cdr segs) hit T)
    (while (and hit (not (equal (car ring) (last ring) tol)))
      (setq hit nil)
      (foreach s segs
        (if (not hit)
          (cond ((equal (car s) (last ring) tol)
                 (setq ring (append ring (cdr s)) hit s))
                ((equal (last s) (last ring) tol)
                 (setq ring (append ring (cdr (reverse s))) hit s)))))
      (if hit (setq segs (vl-remove hit segs))))
    (if (equal (car ring) (last ring) tol) (setq ring (cdr ring)))
    (setq ring (mapcar '(lambda (p) (list (car p) (cadr p))) ring))
    (if (>= (length ring) 3) (setq loops (cons ring loops))))
  loops)

;; outer boundary of the union of the given outlines, using AutoCAD regions
;; (temporary copies; the drawing is left unchanged). nil if it fails.
(defun on:union-ring (enames / ms objs regs r1 parts best ok)
  (setq ms (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
        objs (mapcar '(lambda (e) (vla-Copy (vlax-ename->vla-object e))) enames))
  (setq regs (vl-catch-all-apply 'vlax-invoke (list ms 'AddRegion objs)))
  (foreach o objs (vla-Delete o))
  (if (and (not (vl-catch-all-error-p regs)) regs)
    (progn
      (setq r1 (car regs) ok T)
      (foreach r (cdr regs)
        (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-Boolean (list r1 0 r)))   ; 0 = union
          (progn (setq ok nil) (vl-catch-all-apply 'vla-Delete (list r)))))
      (setq parts (vl-catch-all-apply 'vlax-invoke (list r1 'Explode)))
      (vla-Delete r1)
      (if (vl-catch-all-error-p parts) (setq parts nil ok nil))
      ;; a union in several pieces explodes into regions, not curves
      (foreach o parts (if (= (vla-get-ObjectName o) "AcDbRegion") (setq ok nil)))
      (if ok
        (foreach l (on:chain (mapcar 'on:obj-points parts) 1e-5)
          (if (or (null best) (> (on:area l) (on:area best))) (setq best l))))
      (foreach o parts (vl-catch-all-apply 'vla-Delete (list o)))))
  best)

;; outlines a and b (items) cross each other
(defun on:cross-p (a b / ba bb)
  (setq ba (cadddr a) bb (cadddr b))
  (and (< (car ba) (caddr bb)) (> (caddr ba) (car bb))
       (< (cadr ba) (cadddr bb)) (> (cadddr ba) (cadr bb))
       (vlax-invoke (vlax-ename->vla-object (car a)) 'IntersectWith
                    (vlax-ename->vla-object (car b)) 0)))          ; 0 = acExtendNone

;; Merges outlines that cross each other (for example a flower drawn as
;; overlapping circles) into one item whose ring is their union. Sets
;; *on:extras* to ((first-ename other-ename ...) ...) for each merged set.
(defun on:merge-crossing (items / clusters c hit ring others out)
  (setq *on:extras* nil)
  (foreach it items
    ;; every cluster this outline crosses joins it in one cluster
    (setq hit (vl-remove-if-not
                '(lambda (c) (vl-some '(lambda (x) (on:cross-p it x)) c)) clusters))
    (setq clusters (cons (cons it (apply 'append hit))
                         (vl-remove-if '(lambda (c) (member c hit)) clusters))))
  (foreach c (reverse clusters)
    (if (null (cdr c))
      (setq out (cons (car c) out))
      (progn
        (setq ring (on:union-ring (mapcar 'car c)))
        (if (null ring)
          (progn
            (princ "\n  Could not join crossing outlines; using their convex hull.")
            (setq ring (on:hull (apply 'append (mapcar 'cadr c))))))
        (setq out (cons (list (car (car c)) ring (on:area ring) (on:bbox ring)) out)
              *on:extras* (cons (mapcar 'car c) *on:extras*)))))
  (reverse out))

;; layer and colour of an entity: cut lines and engraving usually differ
(defun on:ent-key (e / d) (setq d (entget e)) (list (cdr (assoc 8 d)) (cdr (assoc 62 d))))

;; The holes of part g that other parts may be nested into: first-level outlines
;; on the same layer and colour as the part's outer outline (so engraving is not
;; taken for a cut-out) with nothing else of the part inside them (a hole that
;; holds an island, text or engraving is not empty).
(defun on:fill-holes (g / key)
  (setq key (on:ent-key (car (car g))))
  (vl-remove-if-not
    '(lambda (hl / ok box)
       (setq ok (equal (on:ent-key (car hl)) key))
       (foreach e (caddr g)
         (if (and ok
                  (not (equal e (car hl)))
                  (setq box (on:ent-box e))
                  (on:box-in-p box (cadddr hl))
                  (on:inside-p (on:box-mid box) (cadr hl)))
           (setq ok nil)))
       ok)
    (cadr g)))

;; all entities of a group: the outer outline and everything inside it
(defun on:g-enames (g) (cons (car (car g)) (caddr g)))

;;; --------------------------------------------------------------------------
;;; JSON job writer
;;; --------------------------------------------------------------------------

(defun on:w-ring (f pts / first)
  (princ "[" f)
  (setq first T)
  (foreach p pts
    (if (not first) (princ "," f))
    (princ (strcat "[" (on:num (car p)) "," (on:num (cadr p)) "]") f)
    (setq first nil))
  (princ "]" f))

(defun on:w-holes (f rings / first)       ; rings: list of point lists
  (princ ",\"holes\":[" f)
  (setq first T)
  (foreach h rings
    (if (not first) (princ "," f))
    (on:w-ring f h)
    (setq first nil))
  (princ "]" f))

;; ring of an item for a place parts must stay INSIDE (a hole to fill, a sheet
;; outline): a circle's polygon is moved in so its corners touch the circle
(defun on:inner-ring (it / d c k)
  (if (= (cdr (assoc 0 (setq d (entget (car it))))) "CIRCLE")
    (progn
      (setq c (cdr (assoc 10 d)) k (cos (/ pi 32)))
      (mapcar '(lambda (p) (list (+ (car c) (* k (- (car p) (car c))))
                                 (+ (cadr c) (* k (- (cadr p) (cadr c))))))
              (cadr it)))
    (cadr it)))

;; sheet specs for the job: ((outer-ring hole-rings count) ...)
(defun on:sheet-specs (sheets)
  (mapcar '(lambda (g) (list (on:inner-ring (car g)) (mapcar 'cadr (cadr g)) *on:sheets*)) sheets))

(defun on:rotations ()
  (cdr (assoc *on:rot* '(("Free" . 0) ("Quarter" . 4) ("Half" . 2) ("None" . 1)))))

(defun on:write-job (fn parts qtys specs wall / f i first fh)
  (setq f (open fn "w"))
  (princ "{\"schema\":\"opennest.job/1\",\"units\":\"drawing\"" f)
  (princ (strcat ",\"spacing\":" (on:num *on:spacing*) ",\"margin\":" (on:num *on:margin*)) f)
  (princ ",\"parts\":[" f)
  (setq i 0)
  (foreach g parts
    (if (> i 0) (princ "," f))
    (princ (strcat "\n{\"id\":" (itoa i) ",\"qty\":" (itoa (nth i qtys))
                   ",\"rotations\":" (itoa (on:rotations)) ",\"outer\":") f)
    (on:w-ring f (cadr (car g)))
    (if (and (= *on:fill* "Yes") (setq fh (on:fill-holes g))) (on:w-holes f (mapcar 'on:inner-ring fh)))
    (princ "}" f)
    (setq i (1+ i)))
  (princ "],\"sheets\":[" f)
  (setq i 0)
  (foreach sp specs
    (if (> i 0) (princ "," f))
    (princ (strcat "\n{\"id\":" (itoa i) ",\"count\":" (itoa (caddr sp)) ",\"outer\":") f)
    (on:w-ring f (car sp))
    (on:w-holes f (cadr sp))
    (if (cadddr sp)                        ; parts already on this sheet
      (progn
        (princ ",\"occupied\":[" f)
        (setq first T)
        (foreach r (cadddr sp)
          (if (not first) (princ "," f))
          (on:w-ring f r)
          (setq first nil))
        (princ "]" f)))
    (princ "}" f)
    (setq i (1+ i)))
  (princ "],\"params\":{" f)
  (princ (cond ((= *on:quality* "Fast") "\"fit_mode\":0,\"iter_mode\":1,\"iter_budget\":400")
               ((= *on:quality* "Best") "\"fit_mode\":3,\"iter_mode\":1,\"iter_budget\":4000")
               (T                        "\"fit_mode\":0,\"iter_mode\":1,\"iter_budget\":4000")) f)
  ;; rows: the bottom-left engine (tidy rows, 90-degree steps for parts with free rotation)
  (if (= *on:engine* "rows") (princ ",\"engine\":\"rows\"" f))
  (princ ",\"seed\":1}" f)
  (princ (strcat ",\"limits\":{\"wall_seconds\":" (itoa wall) "}}\n") f)
  (close f))

;;; --------------------------------------------------------------------------
;;; Running the solver and reading its result
;;; --------------------------------------------------------------------------

(defun on:read-lines (fn / f l acc)
  (if (and (findfile fn) (setq f (open fn "r")))
    (progn
      (while (setq l (read-line f)) (setq acc (cons l acc)))
      (close f)
      (reverse acc))))

;; raw text of a JSON field  "key": value  (value up to , or })
(defun on:field (s key / i j n)
  (if (setq i (vl-string-search (strcat "\"" key "\":") s))
    (progn
      (setq i (+ i (strlen key) 3) n (strlen s))
      (while (and (< i n) (= (substr s (1+ i) 1) " ")) (setq i (1+ i)))
      (if (= (substr s (1+ i) 1) "\"")
        (setq i (1+ i) j (vl-string-search "\"" s i))
        (progn
          (setq j i)
          (while (and (< j n) (not (member (substr s (1+ j) 1) '("," "}" "]"))))
            (setq j (1+ j)))))
      (if (null j) (setq j n))
      (substr s (1+ i) (- j i)))))

;; integer / real field, -1 / 0.0 when the field is absent or null
(defun on:ifield (s key / v)
  (if (and (setq v (on:field s key)) (/= v "null")) (atoi v) -1))
(defun on:rfield (s key / v)
  (if (and (setq v (on:field s key)) (/= v "null")) (on:atof v) 0.0))

;; -> (status error-text placements) ; placement = (part sheet sheet-copy tx ty angle)
(defun on:parse-result (lines / status err pl v clean)
  (foreach l lines
    (if (and (null status) (setq v (on:field l "status"))) (setq status v))
    (if (and (null clean) (setq v (on:field l "clean"))) (setq clean v))
    (if (and (null err) (setq v (on:field l "error"))) (setq err v))
    (if (vl-string-search "{\"part\":" l)
      (setq pl (cons (list (on:ifield l "part")
                           (on:ifield l "sheet_id")      ; missing when unplaced
                           (on:ifield l "sheet_copy")    ; missing when unplaced
                           (on:rfield l "tx")
                           (on:rfield l "ty")
                           (on:rfield l "angle")
                           (on:ifield l "sheet"))
                     pl))))
  (list status err (reverse pl) clean))   ; clean: "true" / "false"

;;; --------------------------------------------------------------------------
;;; Live preview: run the solver in the background and show its progress
;;; --------------------------------------------------------------------------

;; whole text file, read while another program may still be writing it; nil if unreadable
(defun on:read-all (fn / fso f txt)
  (if (findfile fn)
    (progn
      (setq fso (vlax-create-object "Scripting.FileSystemObject"))
      (setq f (vl-catch-all-apply 'vlax-invoke (list fso 'OpenTextFile fn 1 :vlax-false 0)))
      (if (not (vl-catch-all-error-p f))
        (progn
          (setq txt (vl-catch-all-apply 'vlax-invoke (list f 'ReadAll)))
          (if (vl-catch-all-error-p txt) (setq txt nil))
          (vl-catch-all-apply 'vlax-invoke (list f 'Close))
          (vlax-release-object f)))
      (vlax-release-object fso)))
  txt)

;; numbers of a string such as [[0,1.5,2,-0.3],[...]]
(defun on:numbers (s / r)
  (setq s (vl-string-translate "[]," "   " s)
        r (vl-catch-all-apply 'read (list (strcat "(" s ")"))))
  (if (and (not (vl-catch-all-error-p r)) (listp r) (vl-every 'numberp r))
    r
    (on:numbers-slow s)))

;; the same, number by number (used if read cannot take the text)
(defun on:numbers-slow (s / i j n out)
  (setq n (strlen s) i 0)
  (while (< i n)
    (while (and (< i n) (= (substr s (1+ i) 1) " ")) (setq i (1+ i)))
    (setq j i)
    (while (and (< j n) (/= (substr s (1+ j) 1) " ")) (setq j (1+ j)))
    (if (> j i) (setq out (cons (on:atof (substr s (1+ i) (- j i))) out)))
    (setq i j))
  (reverse out))

;; layout in the solver's --live file: ((sheet tx ty angle) ...), or nil while
;; the file is missing, half written or unchanged since the previous call.
;; The solver writes fn.tmp and renames it over fn. On Windows that rename fails
;; while fn is open in another program, and the solver then stops updating the
;; live file. So fn is never opened here: it is first renamed to fn.read (which
;; takes a moment and keeps nothing open), and fn.read is read at leisure. The
;; solver's next rename simply creates a new fn.
(defun on:live-layout (fn / rd txt tr i l out)
  (setq rd (strcat fn ".read"))
  (if (findfile fn)
    (progn
      (if (findfile rd) (vl-file-delete rd))
      (vl-file-rename fn rd)))
  (if (and (setq txt (on:read-all rd))
           (/= txt *on:livetxt*)
           (setq tr (vl-string-right-trim " \r\n" txt))
           (> (strlen tr) 3)
           (= (substr tr (- (strlen tr) 2)) "]]}")
           (setq i (vl-string-search "\"layout\":" txt)))
    (progn
      (setq *on:livetxt* txt
            l (on:numbers (vl-string-right-trim "}\r\n " (substr txt (+ i 10)))))
      (while (>= (length l) 4)
        (setq out (cons (list (fix (car l)) (cadr l) (caddr l) (cadddr l)) out)
              l (cddddr l)))
      (reverse out))))

;; part index of every copy, in job order
(defun on:copy-index (parts qtys / i out)
  (setq i 0)
  (foreach q qtys (repeat q (setq out (cons i out))) (setq i (1+ i)))
  (reverse out))

;; The preview is made of real (temporary) outlines - AutoCAD shows those
;; reliably while the command runs. Each outline has the part's full detail. To
;; keep the undo history small over a long run, only outlines that moved are
;; updated, and at most twice a second.

(defun on:pv-poly (ring dx / e)
  (entmake (append (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "OPENNEST-PREVIEW") '(62 . 4)
                         '(100 . "AcDbPolyline") (cons 90 (length ring)) '(70 . 1))
                   (mapcar '(lambda (p) (list 10 (+ (car p) dx) (cadr p))) ring)))
  (vlax-ename->vla-object (entlast)))

;; moves a preview outline from pose (a tx ty) to pose (an xn yn)
(defun on:pv-move (o pose an xn yn / da c s)
  (setq da (- an (car pose)) c (cos da) s (sin da))
  (vla-TransformBy o (vlax-tmatrix
                       (list (list c (- s) 0.0 (- xn (- (* c (cadr pose)) (* s (caddr pose)))))
                             (list s c 0.0 (- yn (+ (* s (cadr pose)) (* c (caddr pose)))))
                             '(0.0 0.0 1.0 0.0) '(0.0 0.0 0.0 1.0))))
  (list an xn yn))

;; ring rotated by a about the origin and moved by (x y) lies inside sheet g
;; (bounding boxes first, then every corner against the sheet outline)
(defun on:pv-inside-p (ring a x y g / pts sb e)
  (setq pts (on:xform ring a x y)
        sb (cadddr (car g))
        e  (* 1e-6 (+ (- (caddr sb) (car sb)) (- (cadddr sb) (cadr sb))))
        sb (list (- (car sb) e) (- (cadr sb) e) (+ (caddr sb) e) (+ (cadddr sb) e)))
  (and (on:box-in-p (on:bbox pts) sb)
       (or (on:rect-p (cadr (car g)))
           (vl-every '(lambda (p) (on:inside-p p (cadr (car g)))) pts))))

;; *on:pv*: ((object pose shown colour) ...) one per part copy; *on:pvsheets*: ((sheet . object) ...)
(defun on:pv-clear ()
  (foreach x *on:pv* (vl-catch-all-apply 'vla-Delete (list (car x))))
  (foreach x *on:pvsheets* (vl-catch-all-apply 'vla-Delete (list (cdr x))))
  (setq *on:pv* nil *on:pvsheets* nil))

;; shows layout lay: copies take their place, unplaced ones are hidden.
;; smap: (j k) of the drawing sheet for each solver sheet index.
(defun on:pv-show (lay copies parts sheets smap / out jk g dx o l new col ix)
  (if (null *on:pv*)
    (setq *on:pv* (mapcar '(lambda (ix / o)
                             (setq o (on:pv-poly (cadr (car (nth ix parts))) 0.0))
                             (vla-put-Visible o :vlax-false)
                             (list o '(0.0 0.0 0.0) nil 4))
                          copies)))
  (foreach x *on:pv*
    (setq o (car x) l (car lay) lay (cdr lay) ix (car copies) copies (cdr copies))
    (if (or (null l) (< (car l) 0) (null (setq jk (nth (car l) smap))))
      (progn
        (if (caddr x) (vla-put-Visible o :vlax-false))
        (setq out (cons (list o (cadr x) nil (cadddr x)) out)))
      (progn
        (setq g (nth (car jk) sheets) dx (* (cadr jk) (on:pitch g))
              new (list (cadddr l) (+ (cadr l) dx) (caddr l)))
        ;; extra sheet copies appear as they are used
        (if (and (> (cadr jk) 0) (not (assoc (car l) *on:pvsheets*)))
          (setq *on:pvsheets* (cons (cons (car l) (on:pv-poly (cadr (car g)) dx)) *on:pvsheets*)))
        (if (and (caddr x) (equal new (cadr x) 1e-6))
          (setq out (cons x out))                    ; did not move: no change, no undo record
          (progn
            (if (not (caddr x)) (vla-put-Visible o :vlax-true))
            ;; cyan when the part lies inside its sheet, red while the solver still
            ;; has it (partly) outside - it parks parts it has not fitted yet there
            (setq col (if (on:pv-inside-p (cadr (car (nth ix parts))) (cadddr l) (cadr l) (caddr l) g) 4 1))
            (if (/= col (cadddr x)) (vla-put-Color o col))
            (setq out (cons (list o (on:pv-move o (cadr x) (car new) (cadr new) (caddr new)) T col) out))
            (vla-Update o))))))
  (setq *on:pv* (reverse out)))

;; Runs the solver without blocking and, until its result file appears, shows
;; its current best layout (the solver rewrites a small --live file every 0.2 s;
;; the preview follows it at most twice a second). Esc stops the solver early (it
;; keeps the best layout found so far). Returns 0.
(defun on:run-live (exe job res logf wall parts qtys sheets smap / lv cf sh cmd t0 lay copies stop
                      oldecho f l n)
  (setq lv (on:tmp "opennest_live.json")
        cf (on:tmp "opennest_cancel")
        *on:livetxt* nil)
  (foreach fl (list lv (strcat lv ".read") cf res) (if (findfile fl) (vl-file-delete fl)))
  (setq cmd (strcat "cmd /c \"\"" exe "\" \"" job "\" \"" res "\" --max-wall " (itoa wall)
                    " --grace 3 --live \"" lv "\" --interval 0.2"
                    " --cancel-file \"" cf "\" 2> \"" logf "\"\""))
  (setq sh (vlax-create-object "WScript.Shell"))
  (vlax-invoke-method sh 'Run cmd 0 :vlax-false)
  (vlax-release-object sh)
  (setq copies (on:copy-index parts qtys)
        oldecho (getvar "CMDECHO")
        t0 (getvar "MILLISECS"))
  (setvar "CMDECHO" 0)
  (setq *on:oldexe* nil n 0
        *on:run* (list cf res) *on:oldecho* oldecho)   ; for *error*: Esc that aborts the command
  (princ (strcat "\n  Solver: " exe))
  (princ "\n  Press Esc to stop early and keep the best layout so far.")
  (while (and (not (findfile res))
              (not *on:oldexe*)
              (< (- (getvar "MILLISECS") t0) (* 1000 (+ wall 30))))
    ;; wait a little; Esc during the wait asks the solver to stop
    (if (and (vl-catch-all-error-p (vl-catch-all-apply '(lambda () (command "_.DELAY" 250))))
             (not stop))
      (progn
        (setq stop T *on:stopped* T f (open cf "w"))
        (if f (close f))
        (princ "\n  Stopping...")))
    ;; elapsed time on the status bar: shows the run is alive even while the
    ;; solver's best layout does not change
    (grtext -1 (strcat "OpenNest: " (itoa (/ (- (getvar "MILLISECS") t0) 1000)) " / "
                       (itoa wall) " s" (if stop "  stopping..." "  (Esc = stop, keep best)")))
    ;; at most two preview updates a second
    (if (and (> (- (getvar "MILLISECS") n) 500)
             (setq lay (on:live-layout lv))
             (= (length lay) (length copies)))
      (progn
        (on:pv-show lay copies parts sheets smap)
        (setq n (getvar "MILLISECS"))))
    ;; an opennest_job.exe from before the --live option exits at once with a usage message
    (if (and (null *on:livetxt*) (setq l (on:read-all logf)) (vl-string-search "unknown option --live" l))
      (setq *on:oldexe* T)))
  ;; safety net: the solver did not finish in time - tell it to stop
  (if (and (not (findfile res)) (setq f (open cf "w"))) (close f))
  (setvar "CMDECHO" oldecho)
  (setq *on:run* nil *on:oldecho* nil)
  (grtext)
  (on:pv-clear)
  (if (findfile (strcat lv ".read")) (vl-file-delete (strcat lv ".read")))
  0)

;; solver sheet index -> (outline copy) for the main job: sheet-major copies
(defun on:main-smap (sheets / g out)
  (setq g 0)
  (repeat (* (length sheets) *on:sheets*)
    (setq out (cons (list (/ g *on:sheets*) (rem g *on:sheets*)) out) g (1+ g)))
  (reverse out))

;;; --------------------------------------------------------------------------
;;; Keeping the free space of the last sheet in one block
;;; --------------------------------------------------------------------------

;; Re-nests the parts of the last used sheet into its first 1/4, 1/2 or 3/4
;; (along the long side) and keeps the smallest that fits, so the rest of the
;; sheet stays free as one offcut. Returns (placements fraction) - fraction
;; nil when nothing smaller fitted, the sheet is not a rectangle, or the run failed.
(defun on:compact-last (exe parts sheets pl / lastsh lp j k ring b w h qtys used fr frs
                          rect rb holes job res logf wall result ok newpl)
  (setq lastsh (on:last-sheet pl)
        lp (vl-remove-if-not '(lambda (p) (= (nth 6 p) lastsh)) pl))
  (cond
    ((null lp) (list pl nil))
    ((not (on:rect-p (setq ring (cadr (car (nth (cadr (car lp)) sheets))))))
     (princ "\n  The last sheet is not a rectangle: free space not compacted.")
     (list pl nil))
    (T
     (setq j (cadr (car lp)) k (caddr (car lp))
           b (on:bbox ring) w (- (caddr b) (car b)) h (- (cadddr b) (cadr b)))
     ;; parts on that sheet, and the share of the sheet their outlines cover
     (setq qtys (on:count-per-part parts lp)
           used (/ (apply '+ (mapcar '(lambda (n g) (* n (caddr (car g)))) qtys parts)) (* w h))
           frs (vl-remove-if '(lambda (f) (< f used)) '(0.25 0.5 0.75))
           wall (max 10 (/ *on:wall* 2))
           job (on:tmp "opennest_job2.json")
           res (on:tmp "opennest_result2.json")
           logf (on:tmp "opennest_log2.txt"))
     (setq *on:ctx* (list "compact" exe parts sheets pl (nth 5 *on:ctx*)))
     (while (and frs (not ok) (not *on:stopped*))
       (setq fr (car frs) frs (cdr frs))
       (princ (strcat "\n  Trying to fit the last sheet's parts into "
                      (cdr (assoc fr '((0.25 . "a quarter") (0.5 . "half") (0.75 . "three quarters"))))
                      " of it..."))
       (princ)
       (setq rect (if (>= w h)
                    (list (list (car b) (cadr b)) (list (+ (car b) (* fr w)) (cadr b))
                          (list (+ (car b) (* fr w)) (cadddr b)) (list (car b) (cadddr b)))
                    (list (list (car b) (cadr b)) (list (caddr b) (cadr b))
                          (list (caddr b) (+ (cadr b) (* fr h))) (list (car b) (+ (cadr b) (* fr h))))))
       ;; keep-outs that reach into the smaller area
       (setq rb (on:bbox rect)
             holes (vl-remove-if-not
                     '(lambda (hl / hb)
                        (setq hb (on:bbox hl))
                        (and (< (car hb) (caddr rb)) (> (caddr hb) (car rb))
                             (< (cadr hb) (cadddr rb)) (> (cadddr hb) (cadr rb))))
                     (mapcar 'cadr (cadr (nth j sheets)))))
       (if (findfile res) (vl-file-delete res))
       (on:write-job job parts qtys (list (list rect holes 1)) wall)
       (on:run-live exe job res logf wall parts qtys sheets (list (list j k)))
       (setq result (on:parse-result (on:read-lines res)))
       (if (and (member (car result) '("ok" "cancelled"))
                (= (cadddr result) "true")
                (caddr result)
                (not (on:unplaced (caddr result))))
         (setq ok T)))
     (if ok
       (progn
         ;; same sheet copy as before, now packed into the first part of it
         (setq newpl (mapcar '(lambda (p) (list (car p) j k (nth 3 p) (nth 4 p) (nth 5 p) lastsh))
                             (caddr result)))
         (list (append (vl-remove-if '(lambda (p) (= (nth 6 p) lastsh)) pl) newpl) fr))
       (list pl nil)))))

;; fraction of 1 rounded DOWN to sixteenths, reduced: 0.7 -> "11/16", 0.5 -> "1/2"
(defun on:frac (x / n d)
  (setq n (fix (+ 1e-9 (* 16.0 (max 0.0 (min 1.0 x))))))
  (cond ((= n 0) "0")
        ((= n 16) "1")
        (T (setq d (gcd n 16)) (strcat (itoa (/ n d)) "/" (itoa (/ 16 d))))))

(defun on:label (x y ht str)
  (entmake (list '(0 . "TEXT") '(8 . "OPENNEST-FREE") '(62 . 3) (list 10 x y 0.0)
                 (cons 40 ht) (cons 1 str) '(72 . 1) '(73 . 2) (list 11 x y 0.0))))

;; Outlines and labels the clear piece of the last sheet: the whole strip from
;; the far edge of the parts to the end of the sheet (along its long side), as a
;; fraction of the sheet rounded down to sixteenths, with its size. Gaps between
;; parts are not counted. Layer OPENNEST-FREE. Returns the label text, or nil
;; when the clear piece is under 1/16 of the sheet or the sheet is not a rectangle.
(defun on:mark-free (sheets parts pl / lastsh p g b w h dx long edge len free x0 y0 x1 y1 ht txt)
  (setq lastsh (on:last-sheet pl)
        p  (vl-some '(lambda (q) (if (= (nth 6 q) lastsh) q)) pl)
        g  (nth (cadr p) sheets)
        b  (on:bbox (cadr (car g)))
        w  (- (caddr b) (car b)) h (- (cadddr b) (cadr b))
        long (>= w h)
        dx (* (caddr p) (on:pitch g))
        edge (if long (car b) (cadr b)))
  ;; far edge of the placed parts
  (foreach q pl
    (if (= (nth 6 q) lastsh)
      (foreach pt (on:xform (cadr (car (nth (car q) parts))) (nth 5 q) (nth 3 q) (nth 4 q))
        (setq edge (max edge (if long (car pt) (cadr pt)))))))
  (setq len  (if long w h)
        free (/ (- (if long (caddr b) (cadddr b)) edge) len))
  (if (and (on:rect-p (cadr (car g))) (>= free 0.0625))
    (progn
      (if long
        (setq x0 (+ edge dx) y0 (cadr b) x1 (+ (caddr b) dx) y1 (cadddr b))
        (setq x0 (+ (car b) dx) y0 edge x1 (+ (caddr b) dx) y1 (cadddr b)))
      (entmake (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "OPENNEST-FREE") '(62 . 3)
                     '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
                     (list 10 x0 y0) (list 10 x1 y0) (list 10 x1 y1) (list 10 x0 y1)))
      (setq txt (strcat "FREE " (on:frac free) " OF SHEET")
            ht  (* 0.05 (min (- x1 x0) (- y1 y0))))
      (on:label (/ (+ x0 x1) 2.0) (+ (/ (+ y0 y1) 2.0) (* 0.8 ht)) ht txt)
      (on:label (/ (+ x0 x1) 2.0) (- (/ (+ y0 y1) 2.0) (* 0.8 ht)) (* 0.7 ht)
                (strcat (rtos (- x1 x0) 2 1) " x " (rtos (- y1 y0) 2 1)))
      (strcat txt " (" (rtos (- x1 x0) 2 1) " x " (rtos (- y1 y0) 2 1) ")"))))

;;; --------------------------------------------------------------------------
;;; Unplaced parts: a second attempt on the free sheets, then shown on the left
;;; --------------------------------------------------------------------------

;; Nests qtys copies of parts (qtys: one count per part) into what is left of the
;; sheets: FIRST the space on the sheet copies placements pl already use (their
;; parts are sent as "occupied" areas, kept at the normal spacing), THEN the empty
;; sheet copies. Uses the engine *on:engine* names. Returns the new placements
;; (unplaced ones with sheet -1), or nil when the run failed.
(defun on:nest-into (exe parts sheets pl qtys / used j k c free specs smap job res logf result occ sp0)
  ;; used sheet copies, in sheet order
  (foreach p (on:placed pl)
    (if (not (assoc (nth 6 p) used))
      (setq used (cons (list (nth 6 p) (cadr p) (caddr p)) used))))
  (setq used (vl-sort used '(lambda (a b) (< (car a) (car b)))))
  ;; free copies of every sheet outline: ((j k k ...) ...)
  (setq j 0)
  (foreach g sheets
    (setq k 0 c nil)
    (repeat *on:sheets*
      (if (not (vl-some '(lambda (u) (and (= (cadr u) j) (= (caddr u) k))) used)) (setq c (cons k c)))
      (setq k (1+ k)))
    (setq free (cons (cons j (reverse c)) free) j (1+ j)))
  (setq free (reverse free)
        sp0 (on:sheet-specs sheets))
  ;; 1. every used sheet copy on its own, with the outlines of its parts as occupied areas
  (foreach u used
    (setq occ nil)
    (foreach p pl
      (if (= (nth 6 p) (car u))
        (setq occ (cons (on:xform (cadr (car (nth (car p) parts))) (nth 5 p) (nth 3 p) (nth 4 p)) occ))))
    (setq specs (cons (list (car (nth (cadr u) sp0)) (cadr (nth (cadr u) sp0)) 1 occ) specs)
          smap (cons (list (cadr u) (caddr u)) smap)))
  ;; 2. then the empty copies of every outline
  (foreach x free
    (if (cdr x)
      (progn
        (setq specs (cons (list (car (nth (car x) sp0)) (cadr (nth (car x) sp0)) (length (cdr x))) specs))
        (foreach kk (cdr x) (setq smap (cons (list (car x) kk) smap))))))
  (setq specs (reverse specs) smap (reverse smap)
        job (on:tmp "opennest_job3.json")
        res (on:tmp "opennest_result3.json")
        logf (on:tmp "opennest_log3.txt"))
  (if (null specs)
    (progn (princ "\n  No sheet copy is left.") nil)
    (progn
      (if (findfile res) (vl-file-delete res))
      (on:write-job job parts qtys specs *on:wall*)
      (setq *on:ctx* (list "retry" exe parts sheets pl (nth 5 *on:ctx*)))
      (on:run-live exe job res logf *on:wall* parts qtys sheets smap)
      (setq result (on:parse-result (on:read-lines res)))
      (if (and (member (car result) '("ok" "partial" "cancelled")) (= (cadddr result) "true"))
        (mapcar '(lambda (p / jk)
                   (if (and (>= (nth 6 p) 0) (setq jk (nth (nth 6 p) smap)))
                     (list (car p) (car jk) (cadr jk) (nth 3 p) (nth 4 p) (nth 5 p)
                           (+ (* (car jk) *on:sheets*) (cadr jk)))
                     p))
                (caddr result))
        (progn
          (if (cadr result) (princ (strcat "\n  " (cadr result))))
          nil)))))

;; one count per part: how many entries of pl (placements) belong to each part
(defun on:count-per-part (parts pl / out)
  (setq out (mapcar '(lambda (g) 0) parts))
  (foreach p pl
    (setq out (on:set-nth out (car p) (1+ (nth (car p) out)))))
  out)

;; list l with element i replaced by v
(defun on:set-nth (l i v / k)
  (setq k -1)
  (mapcar '(lambda (x) (if (= (setq k (1+ k)) i) v x)) l))

;; Parts the first run left unplaced are nested again, on their own: first into
;; the space left on the used sheets, then onto the empty sheet copies. Returns
;; the placements with every part that now has a place filled in.
(defun on:retry-unplaced (exe parts sheets pl / un np)
  (setq un (on:unplaced pl))
  (if (or (null un) *on:stopped*)
    pl
    (progn
      (princ (strcat "\n  Placing the " (itoa (length un))
                     " unplaced part(s): first in the space left on the used sheets, then on empty sheets..."))
      (if (setq np (on:nest-into exe parts sheets pl (on:count-per-part parts un)))
        (progn
          (princ (strcat "\n  " (itoa (length (on:placed np))) " of them placed in the second attempt."))
          (append (on:placed pl) np))
        (progn (princ "\n  The second attempt failed; those parts stay unplaced.") pl)))))

;;; ---------- Mixed layout style: rectangles in rows, the rest freeform ----------

;; ring is a rectangle in any orientation: 4 corners, all right angles
(defun on:rectangle-p (ring)
  (and (= (length ring) 4)
       (vl-every '(lambda (p0 p1 p2)
                    (<= (abs (+ (* (- (car p1) (car p0)) (- (car p2) (car p1)))
                                (* (- (cadr p1) (cadr p0)) (- (cadr p2) (cadr p1)))))
                        (* 1e-3 (distance p0 p1) (distance p1 p2))))
                 ring
                 (append (cdr ring) (list (car ring)))
                 (append (cddr ring) (list (car ring) (cadr ring))))))

;; Mixed: pass 1 nests the rectangular parts with the Rows engine (tidy rows),
;; pass 2 nests every other part with Freeform into the space that is left, then
;; onto empty sheets. Returns a result like on:parse-result: (status error placements clean).
(defun on:run-mixed (exe job res logf parts qtys sheets / rect rq pq i pl1 r1 np all)
  (setq rect (mapcar '(lambda (g) (on:rectangle-p (cadr (car g)))) parts)
        rq (mapcar '(lambda (r q) (if r q 0)) rect qtys)
        pq (mapcar '(lambda (r q) (if r 0 q)) rect qtys))
  (cond
    ;; only one kind of part: a single run
    ((or (= 0 (apply '+ rq)) (= 0 (apply '+ pq)))
     (setq *on:engine* (if (= 0 (apply '+ pq)) "rows" "physics"))
     (on:write-job job parts qtys (on:sheet-specs sheets) *on:wall*)
     (on:run-live exe job res logf *on:wall* parts qtys sheets (on:main-smap sheets))
     (setq *on:engine* "physics")
     (on:parse-result (on:read-lines res)))
    (T
     (princ (strcat "\n  Mixed: " (itoa (apply '+ rq)) " rectangle(s) in rows first, then "
                    (itoa (apply '+ pq)) " other part(s) freeform."))
     (setq *on:engine* "rows")
     (on:write-job job parts rq (on:sheet-specs sheets) *on:wall*)
     (on:run-live exe job res logf *on:wall* parts rq sheets (on:main-smap sheets))
     (setq r1 (on:parse-result (on:read-lines res)) *on:engine* "physics")
     (cond
       ((not (and (caddr r1) (= (cadddr r1) "true"))) r1)        ; pass 1 failed: report it
       (*on:stopped* (list "cancelled" nil (caddr r1) "true"))
       (T
        (setq pl1 (caddr r1)
              np (on:nest-into exe parts sheets pl1 pq))
        (if (null np)                                            ; pass 2 failed: those parts stay unplaced
          (progn
            (setq i 0)
            (foreach n pq (repeat n (setq np (cons (list i -1 -1 0.0 0.0 0.0 -1) np))) (setq i (1+ i)))))
        (setq all (append pl1 np))
        (list (cond (*on:stopped* "cancelled") ((on:unplaced all) "partial") (T "ok"))
              nil all "true"))))))

;; Copies the parts that are still unplaced to the left of the first sheet,
;; stacked from its top edge down, under a red "UNPLACED (n)" label (layer
;; OPENNEST-UNPLACED). Returns how many were shown.
(defun on:show-unplaced (parts sheets pl / un b gap y w x0 g pb h dx dy)
  (setq un (on:unplaced pl))
  (if (null un)
    0
    (progn
      (setq b (on:bbox (cadr (car (car sheets))))
            gap (* 0.05 (- (caddr b) (car b)))
            y (cadddr b) w 0.0)
      (foreach p un
        (setq pb (on:bbox (cadr (car (nth (car p) parts)))) w (max w (- (caddr pb) (car pb)))))
      (setq x0 (- (car b) gap w))
      (entmake (list '(0 . "TEXT") '(8 . "OPENNEST-UNPLACED") '(62 . 1)
                     (list 10 (+ x0 (/ w 2.0)) (+ y gap) 0.0) (cons 40 (* 0.4 gap))
                     (cons 1 (strcat "UNPLACED (" (itoa (length un)) ")")) '(72 . 1) '(73 . 2)
                     (list 11 (+ x0 (/ w 2.0)) (+ y gap) 0.0)))
      (foreach p un
        (setq g (nth (car p) parts)
              pb (on:bbox (cadr (car g)))
              h (- (cadddr pb) (cadr pb))
              dx (- x0 (car pb))
              dy (- y h (cadr pb)))
        (foreach e (on:g-enames g) (on:copy-move e 0.0 dx dy))
        (setq y (- y h gap)))
      (length un))))


;;; --------------------------------------------------------------------------
;;; Placing the result in the drawing
;;; --------------------------------------------------------------------------

;; X distance between sheet copies: sheet width + 10 %
(defun on:pitch (g / b)
  (setq b (cadddr (car g)))
  (* 1.1 (- (caddr b) (car b))))

;; copy of entity e, rotated by ang about the origin, then moved by (dx dy): one transform
(defun on:copy-move (e ang dx dy / o c s)
  (setq o (vla-Copy (vlax-ename->vla-object e)) c (cos ang) s (sin ang))
  (vla-TransformBy o (vlax-tmatrix (list (list c (- s) 0.0 dx) (list s c 0.0 dy)
                                         '(0.0 0.0 1.0 0.0) '(0.0 0.0 0.0 1.0))))
  o)

;; copies every placed part onto its sheet and draws the extra
;; sheet copies that received parts (copy 0 is the original). -> (placed unplaced sheets)
(defun on:place (parts sheets pl / used key g x)
  (foreach p (on:placed pl)
    (setq g (nth (car p) parts)
          x (+ (nth 3 p) (* (caddr p) (on:pitch (nth (cadr p) sheets)))))
    (foreach e (on:g-enames g) (on:copy-move e (nth 5 p) x (nth 4 p)))
    (setq key (list (cadr p) (caddr p)))
    (if (not (member key used)) (setq used (cons key used))))
  (foreach key used
    (if (> (cadr key) 0)
      (progn
        (setq g (nth (car key) sheets))
        (foreach e (on:g-enames g) (on:copy-move e 0.0 (* (cadr key) (on:pitch g)) 0.0)))))
  (list (length (on:placed pl)) (length (on:unplaced pl)) (length used)))

;; draws layout pl: the parts on the sheets, the unplaced parts on the left and the
;; last sheet's FREE outline. -> (placed unplaced sheets free-text)
(defun on:draw (parts sheets pl / n)
  (setq n (on:place parts sheets pl))
  (on:show-unplaced parts sheets pl)
  (append n (list (if (> (car n) 0) (on:mark-free sheets parts pl)))))

(defun on:delete (enames) (foreach e enames (if (entget e) (entdel e))))
(defun on:delete-parts (parts) (foreach g parts (on:delete (on:g-enames g))))

;; summary line; n from on:draw, nsh = number of sheets to report empty ones (or nil)
(defun on:report (label n nsh)
  (princ (strcat "\nOpenNest " label ": " (itoa (car n)) " part(s) placed on " (itoa (caddr n))
                 (if nsh (strcat " of " (itoa nsh)) "") " sheet(s)"
                 (if (> (cadr n) 0) (strcat ", " (itoa (cadr n)) " did not fit (shown on the left)") "")
                 (if (and nsh (< (caddr n) nsh)) (strcat "; " (itoa (- nsh (caddr n))) " sheet(s) now empty") "")
                 (if (cadddr n) (strcat "; last sheet: " (cadddr n)) "")
                 ". Use U to undo.")))

;;; --------------------------------------------------------------------------
;;; Esc while the solver runs
;;; --------------------------------------------------------------------------

;; places layout pl, deletes the originals (del = "Yes") and the old labels of
;; OPENNESTREOPT (*on:junk*), and prints a summary
(defun on:finish (pl parts sheets del / n)
  (setq n (on:draw parts sheets pl))
  (if (= del "Yes") (on:delete-parts parts))
  (on:delete *on:junk*)
  (setq *on:junk* nil)
  (on:report "stopped" n nil))

;; Called from *error* when Esc (or any error) ends the command while a solver
;; run is active: tells the solver to stop, waits for its best layout (it stops
;; within a few seconds and verifies the layout), then places it. During the
;; second attempt or the last-sheet re-nests, the layout from before is placed.
;; *on:ctx* = (stage exe parts sheets layout-before delete-originals)
(defun on:esc-finish (/ run cf res t0 f result ctx)
  (setq run *on:run* *on:run* nil cf (car run) res (cadr run) ctx *on:ctx*)
  (princ "\nStopping OpenNest - waiting for the best layout found so far...")
  (if (setq f (open cf "w")) (close f))
  (setq t0 (getvar "MILLISECS"))
  (while (and (not (findfile res)) (< (- (getvar "MILLISECS") t0) 15000))
    (grtext -1 (strcat "OpenNest: stopping... " (itoa (/ (- (getvar "MILLISECS") t0) 1000)) " s")))
  (grtext)
  (cond
    ((null ctx) (princ "\nOpenNest stopped."))
    ((= (car ctx) "main")
     (setq result (on:parse-result (on:read-lines res)))
     (if (and (caddr result) (= (cadddr result) "true"))
       (on:finish (caddr result) (nth 2 ctx) (nth 3 ctx) (nth 5 ctx))
       (princ "\nOpenNest was stopped before it had a usable layout; nothing was placed.")))
    (T (on:finish (nth 4 ctx) (nth 2 ctx) (nth 3 ctx) (nth 5 ctx)))))

;;; --------------------------------------------------------------------------
;;; Prompts
;;; --------------------------------------------------------------------------

(defun on:get-int (msg def / v)
  (initget 6)
  (if (setq v (getint (strcat msg " <" (itoa def) ">: "))) v def))

(defun on:get-dist (msg def / v)
  (initget 4)
  (if (setq v (getdist (strcat msg " <" (rtos def 2 4) ">: "))) v def))

(defun on:get-kw (msg kws def / v)
  (initget kws)
  (if (setq v (getkword (strcat msg " [" (vl-string-translate " " "/" kws) "] <" def ">: ")))
    v def))

(defun on:ask-qtys (parts / v i qtys)
  (initget 6 "Each")
  (setq v (getint (strcat "\nCopies of each part or [Each] <" (itoa *on:qty*) ">: ")))
  (cond
    ((= v "Each")
     (setq i 1)
     (foreach g parts
       (foreach e (on:g-enames g) (redraw e 3))
       (setq qtys (cons (on:get-int (strcat "\nCopies of highlighted part " (itoa i)
                                            "/" (itoa (length parts)))
                                    *on:qty*)
                        qtys))
       (foreach e (on:g-enames g) (redraw e 4))
       (setq i (1+ i)))
     (reverse qtys))
    (T
     (if v (setq *on:qty* v))
     (mapcar '(lambda (g) *on:qty*) parts))))


;; the settings both commands ask for (remembered as the next defaults)
(defun on:ask-settings ()
  (setq *on:spacing*  (on:get-dist "\nSpacing between parts" *on:spacing*)
        *on:margin*   (on:get-dist "\nMargin from sheet edges" *on:margin*)
        *on:style*    (on:get-kw   "\nLayout style (Rows = tidy bottom-left rows, Mixed = rectangles in rows + others freeform)" "Freeform Rows Mixed" *on:style*)
        *on:rot*      (on:get-kw   "\nRotation (Quarter = 90 deg steps, Half = 180 deg steps)" "Free Quarter Half None" *on:rot*)
        *on:quality*  (on:get-kw   "\nQuality" "Fast Normal Best" *on:quality*)
        *on:fill*     (on:get-kw   "\nNest small parts inside the holes of larger parts?" "Yes No" *on:fill*)
        *on:wall*     (on:get-int  "\nTime limit in seconds" *on:wall*)
        *on:block*    (on:get-kw   "\nKeep the last sheet's free space in one block (free half / quarter)?" "Yes No" *on:block*)
        *on:engine*   (if (= *on:style* "Rows") "rows" "physics")))

;;; --------------------------------------------------------------------------
;;; What both commands share: start and end, solving, refining
;;; --------------------------------------------------------------------------

;; start of a command: state reset, one undo group (a single U undoes the command)
(defun on:begin ()
  (setq *on:doc* (vla-get-ActiveDocument (vlax-get-acad-object))
        *on:oldzin* (getvar "DIMZIN")
        *on:oldsheets* nil
        *on:run* nil *on:ctx* nil *on:junk* nil *on:stopped* nil *on:oldexe* nil
        *on:engine* "physics")
  (vla-StartUndoMark *on:doc*))

;; end of a command, also after an error or Esc
(defun on:end ()
  (setq *on:run* nil *on:ctx* nil *on:junk* nil)
  (if *on:oldsheets* (setq *on:sheets* *on:oldsheets* *on:oldsheets* nil))
  (if *on:oldzin* (setvar "DIMZIN" *on:oldzin*))
  (setq *on:oldzin* nil)
  (vla-EndUndoMark *on:doc*)
  (princ))

;; *error* of both commands: Esc while the solver runs places its best layout
(defun on:err (msg)
  (grtext)
  (on:pv-clear)
  (if *on:oldecho* (setvar "CMDECHO" *on:oldecho*))
  (setq *on:oldecho* nil)
  (if (not (member msg '("Function cancelled" "quit / exit abort")))
    (princ (strcat "\nOpenNest error: " msg)))
  (if *on:run* (on:esc-finish))
  (on:end))

;; Writes the job and runs the solver (both passes for Mixed) with the live
;; preview. Returns the result (status error placements clean), or nil after
;; saying why there is no usable layout.
(defun on:solve (exe parts qtys sheets / job res logf result)
  (setq job (on:tmp "opennest_job.json")
        res (on:tmp "opennest_result.json")
        logf (on:tmp "opennest_log.txt"))
  (if (findfile res) (vl-file-delete res))
  (setvar "DIMZIN" 0)                       ; exact numbers in the job file
  (on:write-job job parts qtys (on:sheet-specs sheets) *on:wall*)
  (princ (strcat "\nNesting (up to " (itoa *on:wall*) " s)..."))
  (princ)
  (if (= *on:style* "Mixed")
    (setq result (on:run-mixed exe job res logf parts qtys sheets))
    (progn
      (on:run-live exe job res logf *on:wall* parts qtys sheets (on:main-smap sheets))
      (setq result (on:parse-result (on:read-lines res)))))
  (cond
    (*on:oldexe*
     (princ (strcat "\nThis opennest_job.exe is an older version without the live preview:\n  " exe
                    "\nRun OPENNESTEXE and choose the opennest_job.exe from the latest OpenNest-AutoCAD.zip."))
     nil)
    ((member (car result) '(nil "error"))
     (princ "\nOpenNest failed.")
     (if (cadr result) (princ (strcat "\n  " (cadr result))))
     (foreach l (on:read-lines logf) (princ (strcat "\n  " l)))
     (princ (strcat "\n  Job file: " job))
     nil)
    ((/= (cadddr result) "true")
     (princ (strcat "\nOpenNest reached the time limit before it found a layout without overlaps,"
                    " so nothing was placed. Raise the time limit (now "
                    (itoa *on:wall*) " s) or choose Fast quality."))
     nil)
    (T result)))

;; second attempt for unplaced parts, then the last sheet's free space in one block
(defun on:refine (exe parts sheets pl / cl)
  (setq pl (on:retry-unplaced exe parts sheets pl))
  (if (and (= *on:block* "Yes") (not *on:stopped*))
    (progn
      (setq cl (on:compact-last exe parts sheets pl))
      (if (null (cadr cl)) (princ "\n  No smaller area fitted: the last sheet is left as nested."))
      (car cl))
    pl))

;;; --------------------------------------------------------------------------
;;; OPENNEST
;;; --------------------------------------------------------------------------

(defun c:OPENNEST (/ *error* exe ss pnames snames parts sheets qtys n del r pl)
  (defun *error* (msg) (on:err msg))
  (on:begin)
  (cond
    ((not (setq exe (on:exe-path)))
     (princ "\nOpenNest: opennest_job.exe not found - run OPENNESTEXE to locate it."))

    ((progn
       (princ "\nSelect the PARTS (everything inside a part's outline moves with it): ")
       (not (setq ss (ssget))))
     (princ "\nNothing selected."))

    ((progn
       (setq pnames (on:ss->list ss))
       (princ "\nSelect the SHEET outline(s) (outlines inside a sheet are keep-out areas): ")
       (not (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,ELLIPSE,SPLINE"))))))
     (princ "\nNo sheet selected."))

    ((null (setq snames (on:ss->list ss)
                 sheets (on:collect snames)))
     (princ "\nNo usable sheet outline."))

    ((progn
       ;; an outline picked as a sheet (or keep-out) is never also a part
       (setq n (length pnames)
             pnames (vl-remove-if '(lambda (e) (member e snames)) pnames))
       (if (> n (length pnames))
         (princ (strcat "\n  " (itoa (- n (length pnames)))
                        " sheet outline(s) removed from the parts selection.")))
       (null (setq parts (on:collect pnames))))
     (princ "\nNo usable part outlines."))

    (T
     (princ (strcat "\n" (itoa (length parts)) " part(s), " (itoa (length sheets)) " sheet outline(s)."))
     (setq qtys        (on:ask-qtys parts)
           *on:sheets* (on:get-int "\nCopies of each sheet available" *on:sheets*))
     (on:ask-settings)
     (setq del (on:get-kw "\nDelete the original parts afterwards?" "Yes No" "No")
           *on:ctx* (list "main" exe parts sheets nil del))
     (if (setq r (on:solve exe parts qtys sheets))
       (progn
         (setq pl (on:refine exe parts sheets (caddr r))
               n  (on:draw parts sheets pl))
         (if (= del "Yes") (on:delete-parts parts))
         (on:report (car r) n nil)))))
  (on:end))

;;; --------------------------------------------------------------------------
;;; OPENNESTREOPT: nest the parts already on sheets again
;;; --------------------------------------------------------------------------

;; (ename ring area bbox) of a usable closed outline, or nil
(defun on:item (e / r) (if (setq r (on:ring e)) (list e r (on:area r) (on:bbox r))))

;; entities on the command's own layers (FREE and UNPLACED labels, preview, and the
;; OPENNEST-TAGS letters of older versions)
(defun on:own-layer-p (e) (wcmatch (strcase (cdr (assoc 8 (entget e)))) "OPENNEST-*"))

;; an entity with box b lies inside sheet group sh: b inside the sheet's box and
;; the middle of b inside the sheet outline
(defun on:in-sheet-p (b sh)
  (and b (on:box-in-p b (cadddr (car sh))) (on:inside-p (on:box-mid b) (cadr (car sh)))))

;; index of the sheet that holds part g (by the first point of its outline), or nil
(defun on:sheet-of (g sheets / i hit)
  (setq i 0)
  (foreach sh sheets
    (if (and (null hit) (on:inside-p (car (cadr (car g))) (cadr (car sh)))) (setq hit i))
    (setq i (1+ i)))
  hit)

;; the layout the parts have now: each on the sheet that holds it, the rest unplaced
(defun on:current-layout (parts sheets / i k)
  (setq i -1)
  (mapcar '(lambda (g)
             (setq i (1+ i) k (on:sheet-of g sheets))
             (if k (list i k 0 0.0 0.0 0.0 k) (list i -1 -1 0.0 0.0 0.0 -1)))
          parts))

;; (sheets-used unplaced area-on-last-sheet) of layout pl
(defun on:layout-score (parts pl / lastsh)
  (setq lastsh (on:last-sheet pl))
  (list (length (vl-remove-if '(lambda (s) (< s 0))
                              (on:unique (mapcar '(lambda (p) (nth 6 p)) pl))))
        (length (on:unplaced pl))
        (apply '+ (mapcar '(lambda (p) (if (= (nth 6 p) lastsh) (caddr (car (nth (car p) parts))) 0.0))
                          pl))))

(defun on:unique (l / out) (foreach x l (if (not (member x out)) (setq out (cons x out)))) out)

;; new layout better than old: fewer unplaced, else fewer sheets, else at least
;; 1 % less on the last sheet
(defun on:better-p (new old)
  (or (< (cadr new) (cadr old))
      (and (= (cadr new) (cadr old))
           (or (< (car new) (car old))
               (and (= (car new) (car old)) (< (caddr new) (* 0.99 (caddr old))))))))

(defun c:OPENNESTREOPT (/ *error* exe ss items sheets snames pnames xnames junk bx parts old new r pl n)
  (defun *error* (msg) (on:err msg))
  (on:begin)
  (cond
    ((not (setq exe (on:exe-path)))
     (princ "\nOpenNest: opennest_job.exe not found - run OPENNESTEXE to locate it."))

    ((progn
       (princ "\nSelect the SHEET outlines to re-optimize (the parts on them are found automatically): ")
       (not (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,ELLIPSE,SPLINE")
                              (-4 . "<NOT") (8 . "OPENNEST-*") (-4 . "NOT>"))))))
     (princ "\nNo sheet selected."))

    ((progn
       ;; an outline inside another selected outline is a part, not a sheet
       (setq items (vl-remove 'nil (mapcar 'on:item (on:ss->list ss)))
             sheets (vl-remove-if '(lambda (a)
                                     (vl-some '(lambda (b) (and (not (eq a b)) (> (caddr b) (caddr a))
                                                                (on:ring-in-p a b)))
                                              items))
                                  items))
       (null sheets))
     (princ "\nNo usable sheet outline."))

    (T
     ;; one sheet per outline, left to right, then top to bottom: the first ones are filled first
     (setq sheets (vl-sort (mapcar '(lambda (it) (list it nil nil)) sheets)
                           '(lambda (a b / ba bb)
                              (setq ba (cadddr (car a)) bb (cadddr (car b)))
                              (if (equal (car ba) (car bb) 1e-6)
                                (> (cadddr ba) (cadddr bb))
                                (< (car ba) (car bb)))))
           snames (mapcar 'caar sheets))
     ;; everything inside the sheets, except the sheets and the command's own labels
     (foreach e (on:ss->list (ssget "_X" (list (cons 410 (getvar "CTAB")))))
       (if (and (not (member e snames))
                (setq bx (on:ent-box e))
                (vl-some '(lambda (sh) (on:in-sheet-p bx sh)) sheets))
         (if (on:own-layer-p e) (setq junk (cons e junk)) (setq pnames (cons e pnames)))))
     (princ "\nSelect extra parts to add, such as the UNPLACED ones, or press Enter for none: ")
     (foreach e (on:ss->list (ssget))
       (if (not (or (member e snames) (member e pnames) (member e junk)))
         (if (on:own-layer-p e) (setq junk (cons e junk)) (setq xnames (cons e xnames)))))
     (cond
       ((null (setq parts (on:collect (append (reverse pnames) (reverse xnames)))))
        (princ "\nNo parts found on the selected sheets."))
       (T
        (setq old (on:layout-score parts (on:current-layout parts sheets)))
        (princ (strcat "\n" (itoa (length parts)) " part(s) on " (itoa (car old)) " of "
                       (itoa (length sheets)) " sheet(s)"
                       (if (> (cadr old) 0) (strcat ", " (itoa (cadr old)) " extra") "") "."))
        (on:ask-settings)
        ;; every selected outline is one sheet; Esc places the best layout so far and
        ;; removes the old parts and FREE labels
        (setq *on:oldsheets* *on:sheets* *on:sheets* 1
              *on:junk* junk
              *on:ctx* (list "main" exe parts sheets nil "Yes"))
        (if (setq r (on:solve exe parts (mapcar '(lambda (g) 1) parts) sheets))
          (progn
            (setq pl (on:refine exe parts sheets (caddr r))
                  new (on:layout-score parts pl))
            (princ (strcat "\n  Before: " (itoa (car old)) " sheet(s), " (itoa (cadr old)) " unplaced."
                           "  After: " (itoa (car new)) " sheet(s), " (itoa (cadr new)) " unplaced"
                           (if (= (car new) (car old))
                             (strcat ", last sheet " (rtos (* 100.0 (/ (caddr new) (max (caddr old) 1e-9))) 2 0)
                                     "% of its old load")
                             "")
                           "."))
            (if (or (on:better-p new old)
                    (= "Yes" (on:get-kw "\nThe new layout is not better. Use it anyway?" "Yes No" "No")))
              (progn
                (on:delete junk)
                (setq *on:junk* nil
                      n (on:draw parts sheets pl))
                (on:delete-parts parts)
                (on:report "re-optimized" n (length sheets)))
              (princ "\nKept the old layout; the sheets are unchanged."))))))))
  (on:end))

(princ "\nOpenNest loaded. Commands: OPENNEST, OPENNESTREOPT, OPENNESTEXE.")
(princ)
