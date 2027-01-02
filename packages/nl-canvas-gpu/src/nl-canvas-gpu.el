;;; nl-canvas-gpu.el --- nl-canvas drawing on the GPU  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; A canvas made by `nl-canvas-gpu-create' is an nl-canvas canvas whose
;; lowest level of drawing is replaced.  Paths, strokes, text, clipping and
;; state stay in nl-canvas.  Large shapes use GPU coverage with exact
;; fixed-point edge setup in Lisp; small shapes use the Lisp rasterizer.
;; Blending, gradients, pictures, compositing and blur run on the GPU,
;; with the integer arithmetic of the CPU code.  The pixel vector of the
;; canvas is filled only when something needs it on the CPU.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nelisp-gpu-frame)
(require 'nl-canvas-native nil t)      ; coverage in machine code

(declare-function nl-canvas-native-coverage "nl-canvas-native")

(defgroup nl-canvas-gpu nil
  "Canvas drawing on the GPU."
  :group 'multimedia)

(defcustom nl-canvas-gpu-memory-limit (* 256 1024 1024)
  "Bytes of canvases and pictures kept on the GPU before the oldest leave."
  :type 'integer)

(defcustom nl-canvas-gpu-batch-limit 3000
  "Number of dispatches collected before they are submitted."
  :type 'integer)

(defconst nl-canvas-gpu--upload-limit (* 16 1024 1024)
  "Coverage bytes collected before a batch is submitted.")

;;;; Kernels

(defun nl-canvas-gpu--coverage (&rest body)
  "Statements setting c to the coverage of the pixel, then running BODY.
The coverage is bytes starting at word `off', or 255 when `off' is all ones."
  (append
   '((declare c :uint 255)
     (when (< off 4294967295)
       (declare mi :uint (+ (* j w) i))
       (set c (& (>> (bitcast-u (aref M (+ off (>> mi 2)))) (<< (& mi 3) 3)) 255))))
   body))

(defconst nl-canvas-gpu--blend
  '((when (> c 0)
      (declare a :uint (/ (+ (* (/ (+ (* (& color 255) alpha) 127) 255) c) 127) 255))
      (declare sc :uint (bor (>> color 8) (<< (& color 255) 24)))
      (when (> a 0)
        (declare d :uint (bitcast-u (aref D p)))
        (declare wt :uint (/ (+ (* (>> d 24) (- 255 a)) 127) 255))
        (declare oa :uint (+ a wt))
        (declare hf :uint (>> oa 1))
        (declare cr :uint (/ (+ (+ (* (& (>> sc 16) 255) a)
                                   (* (& (>> d 16) 255) wt)) hf) oa))
        (declare cg :uint (/ (+ (+ (* (& (>> sc 8) 255) a)
                                   (* (& (>> d 8) 255) wt)) hf) oa))
        (declare cb :uint (/ (+ (+ (* (& sc 255) a) (* (& d 255) wt)) hf) oa))
        (store (aref D p)
               (bitcast-f (bor (bor (<< oa 24) (<< cr 16))
                               (bor (<< cg 8) cb)))))))
  "Source-over of COLOR (#xRRGGBBAA) times ALPHA and coverage C on pixel P.")

(defun nl-canvas-gpu--param (k)
  "Expression for float parameter K, stored before the coverage."
  (list 'aref 'M (list '+ 'par k)))

(defun nl-canvas-gpu--gradient (nparams position)
  "Kernel body blending a table at POSITION, which sets q and found.
The table follows the NPARAMS parameters."
  (apply #'nelisp-gpu-frame--area
         (apply #'nl-canvas-gpu--coverage
                '(declare found :uint 0)
                '(declare q :float 0.0)
                (append
                 position
                 (list (list 'declare 'nparams :uint nparams))
                 (list (append
                        '(when (= found 1)
                           (declare k :uint 0)
                           (when (> q 0.0) (set k (uint (+ (* q 1023.0) 0.5))))
                           (when (>= q 1.0) (set k 1023))
                           (declare color :uint (bitcast-u (aref M (+ (+ par nparams) k)))))
                        nl-canvas-gpu--blend))))))

(defun nl-canvas-gpu--weight (kind other)
  (pcase kind (0 0) (1 255) (2 other) (_ (list '- 255 other))))

(defun nl-canvas-gpu--porter-statements ()
  "Statements computing r from s and d for the factors fa and fb.
Colours are ARGB words; a factor is 0 zero, 1 one, 2 other, 3 inverse."
  '((declare sa :uint (>> s 24))
    (declare da :uint (>> d 24))
    (declare ka :uint 0)
    (when (= fa 1) (set ka 255))
    (when (= fa 2) (set ka da))
    (when (= fa 3) (set ka (- 255 da)))
    (declare kb :uint 0)
    (when (= fb 1) (set kb 255))
    (when (= fb 2) (set kb sa))
    (when (= fb 3) (set kb (- 255 sa)))
    (declare ws :uint (* sa ka))
    (declare wd :uint (* da kb))
    (declare wsum :uint (+ ws wd))
    (declare r :uint 0)
    (when (>= wsum 128)
      (declare oa :uint (/ (+ wsum 127) 255))
      (when (> oa 255) (set oa 255))
      (declare dv :uint wsum)
      (when (> dv 65025) (set dv 65025))
      (declare hf :uint (>> dv 1))
      (declare cr :uint (/ (+ (+ (* (& (>> s 16) 255) ws)
                                 (* (& (>> d 16) 255) wd)) hf) dv))
      (when (> cr 255) (set cr 255))
      (declare cg :uint (/ (+ (+ (* (& (>> s 8) 255) ws)
                                 (* (& (>> d 8) 255) wd)) hf) dv))
      (when (> cg 255) (set cg 255))
      (declare cb :uint (/ (+ (+ (* (& s 255) ws) (* (& d 255) wd)) hf) dv))
      (when (> cb 255) (set cb 255))
      (set r (bor (bor (<< oa 24) (<< cr 16)) (bor (<< cg 8) cb))))))

(defun nl-canvas-gpu--lerp-statements ()
  "Statements mixing d and r by the clip value m into r."
  '((when (< m 255)
      (declare kd :uint (* (>> d 24) (- 255 m)))
      (declare kr :uint (* (>> r 24) m))
      (declare kw :uint (+ kd kr))
      (declare out :uint 0)
      (when (>= kw 128)
        (declare kh :uint (>> kw 1))
        (set out (bor (bor (<< (/ (+ kw 127) 255) 24)
                           (<< (/ (+ (+ (* (& (>> d 16) 255) kd)
                                        (* (& (>> r 16) 255) kr)) kh) kw) 16))
                      (bor (<< (/ (+ (+ (* (& (>> d 8) 255) kd)
                                        (* (& (>> r 8) 255) kr)) kh) kw) 8)
                           (/ (+ (+ (* (& d 255) kd) (* (& r 255) kr)) kh) kw)))))
      (set r out))))

(defcustom nl-canvas-gpu-coverage-min-pixels 4096
  "Minimum bounding-box area for computing coverage on the GPU."
  :type 'integer :group 'nl-canvas-gpu)

(defcustom nl-canvas-gpu-coverage-uncached-mask-min-edges
  (if (boundp 'nelisp-version) nil 128)
  "Minimum vertex count for GPU coverage with an unshared clip mask.
Nil chooses the Lisp rasterizer for such masks.  Mask packing has a
substantial cost when none of its rows can be reused."
  :type '(choice (const :tag "Use Lisp" nil) integer)
  :group 'nl-canvas-gpu)

(defconst nl-canvas-gpu--coverage-edge-limit 256)
(defconst nl-canvas-gpu--coverage-scratch-limit (* 4 1024 1024))

;; One invocation per sample row.  Sort the clamped crossings using the
;; same (x * 4 + direction) key as the rasterizer, then compact the
;; inside intervals in place.  X is biased by 2^31 so that unsigned
;; comparisons implement signed fixed-point comparisons.
(defconst nl-canvas-gpu--crossing-kernel
  '(:buffers (M S) :push (edges n w h samples rule) :local-size 64
    :body
    ((declare row :uint (gid-x))
     (when (< row (* h samples))
       (declare base :uint (* row (+ n 1)))
       (declare count :uint 0)
       (for (e 0 n)
         (declare at :uint (+ edges (* e 5)))
         (declare first :uint (bitcast-u (aref M at)))
         (when (>= row first)
           (when (< row (bitcast-u (aref M (+ at 1))))
             (declare fixed :uint
                      (+ (bitcast-u (aref M (+ at 2)))
                         (* (- row first) (bitcast-u (aref M (+ at 3))))))
             (declare x :uint 0)
             (when (> fixed 2147483648)
               (set x (>> (- fixed 2147483648) 8)))
             (when (> x (* w 256)) (set x (* w 256)))
             (declare key :uint (+ (* x 4) (bitcast-u (aref M (+ at 4)))))
             (declare pos :uint count)
             (for (k 0 count)
               (declare prev :uint (bitcast-u (aref S (+ base pos))))
               (when (<= prev key) (set k count))
               (when (> prev key)
                 (store (aref S (+ (+ base pos) 1)) (bitcast-f prev))
                 (set pos (- pos 1))))
             (store (aref S (+ (+ base pos) 1)) (bitcast-f key))
             (set count (+ count 1)))))
       (declare wind :uint 0)
       (declare inside :uint 0)
       (declare from :uint 0)
       (declare used :uint 0)
       (for (k 0 count)
         (declare key :uint (bitcast-u (aref S (+ (+ base k) 1))))
         (set wind (+ wind (- (* (& key 1) 2) 1)))
         (declare next :uint wind)
         (when (= rule 1) (set next (& wind 1)))
         (when (= inside 0)
           (when (> next 0) (set from (>> key 2))))
         (when (> inside 0)
           (when (= next 0)
             (declare to :uint (>> key 2))
             (when (> to from)
               (store (aref S (+ (+ base used) 1)) (bitcast-f from))
               (store (aref S (+ (+ base used) 2)) (bitcast-f to))
               (set used (+ used 2)))))
         (set inside next))
       (store (aref S base) (bitcast-f used))))))

;; One invocation owns a packed output word, including words spanning
;; two pixel rows.  Intersect each sample's disjoint intervals with
;; the pixel; only then quantize to bytes and multiply by the clip.
(defconst nl-canvas-gpu--raster-kernel
  (list :buffers '(M S) :push '(out mask n w h samples) :local-size 64
        :body
        `((declare word :uint (gid-x))
          (when (< (* word 4) (* w h))
            (declare packed :uint 0)
            (declare p :uint (* word 4))
            (declare lane :uint 0)
            ;; Usually a word occupies a single row.  Split at row
            ;; boundaries without rereading the intervals for each byte.
            (for (segment 0 4)
              (when (< lane 4)
                (when (< p (* w h))
                  (declare col :uint (% p w))
                  (declare lanes :uint (- 4 lane))
                  (when (> lanes (- w col)) (set lanes (- w col)))
                  (declare lo :uint (* col 256))
                  (declare hi :uint (+ lo (* lanes 256)))
                  ,@(cl-loop for a in '(a0 a1 a2 a3) collect
                             `(declare ,a :uint 0))
                  (for (k 0 samples)
                    (declare base :uint (* (+ (* (/ p w) samples) k) (+ n 1)))
                    (declare count :uint (bitcast-u (aref S base)))
                    (for (j 0 (/ count 2))
                      (declare from :uint (bitcast-u (aref S (+ (+ base (* j 2)) 1))))
                      (declare to :uint (bitcast-u (aref S (+ (+ base (* j 2)) 2))))
                      (when (>= from hi) (set j (/ count 2)))
                      (when (< from hi)
                        (when (> to lo)
                          ,@(cl-loop
                             for a in '(a0 a1 a2 a3) for i from 0
                             collect
                             `(when (> lanes ,i)
                                (declare l :uint (+ lo ,(* i 256)))
                                (declare r :uint (+ l 256))
                                (when (< from r)
                                  (when (> to l)
                                    (declare f :uint from)
                                    (declare t1 :uint to)
                                    (when (< f l) (set f l))
                                    (when (> t1 r) (set t1 r))
                                    (set ,a (+ ,a (- t1 f)))))))))))
                  ,@(cl-loop
                     for a in '(a0 a1 a2 a3) for i from 0
                     collect
                     `(when (> lanes ,i)
                        (declare c :uint (/ (* ,a 255) (* samples 256)))
                        (when (< mask 4294967295)
                          (declare q :uint (+ p ,i))
                          (declare m :uint
                                   (& (>> (bitcast-u (aref M (+ mask (>> q 2))))
                                          (<< (& q 3) 3)) 255))
                          (set c (/ (+ (* c m) 127) 255)))
                        (set packed (bor packed (<< c (* (+ lane ,i) 8))))))
                  (set lane (+ lane lanes))
                  (set p (+ p lanes)))))
            (store (aref M (+ out word)) (bitcast-f packed))))))

(defconst nl-canvas-gpu--kernels
  (list
   (cons 'cv-crossings nl-canvas-gpu--crossing-kernel)
   (cons 'cv-coverage nl-canvas-gpu--raster-kernel)
   (cons 'cv-fill
         (list :buffers '(D) :push '(x y w h color W) :local-size 64
               :body (apply #'nelisp-gpu-frame--area
                            '((store (aref D p) (bitcast-f color))))))
   (cons 'cv-solid
         (list :buffers '(D M) :push '(x y w h W off color alpha) :local-size 64
               :body (apply #'nelisp-gpu-frame--area
                            (apply #'nl-canvas-gpu--coverage
                                   nl-canvas-gpu--blend))))
   (cons 'cv-linear
         (list
          :buffers '(D M) :push '(x y w h W off par alpha) :local-size 64
          :body (nl-canvas-gpu--gradient
                 3 (list
                  (list 'set 'q
                        (list '+ (list '+ (nl-canvas-gpu--param 0)
                                       (list '* (nl-canvas-gpu--param 1)
                                             '(+ (float px) 0.5)))
                              (list '* (nl-canvas-gpu--param 2)
                                    '(+ (float py) 0.5))))
                  '(set found 1)))))
   (cons 'cv-radial
         (list
          :buffers '(D M) :push '(x y w h W off par alpha) :local-size 64
          :body
          (nl-canvas-gpu--gradient
           12 (append
            (cl-loop for name in '(ia ib ic id ie if x0 y0 r0 fx fy fdr)
                     for k from 0
                     collect (list 'declare name :float (nl-canvas-gpu--param k)))
            '((declare cx :float (+ (float px) 0.5))
              (declare cy :float (+ (float py) 0.5))
              (declare ux :float (- (+ (+ (* ia cx) (* ic cy)) ie) x0))
              (declare uy :float (- (+ (+ (* ib cx) (* id cy)) if) y0))
              (declare qa :float (- (+ (* fx fx) (* fy fy)) (* fdr fdr)))
              (declare qb :float (+ (+ (* ux fx) (* uy fy)) (* r0 fdr)))
              (declare qc :float (- (+ (* ux ux) (* uy uy)) (* r0 r0)))
              (declare flat :uint 0)
              (when (< qa 0.000000001)
                (when (> qa -0.000000001) (set flat 1)))
              (when (= flat 1)
                (when (> (* qb qb) 0.0)
                  (set q (/ qc (* 2.0 qb)))
                  (when (>= (+ r0 (* q fdr)) 0.0) (set found 1))))
              (when (= flat 0)
                (declare disc :float (- (* qb qb) (* qa qc)))
                (when (>= disc 0.0)
                  (declare root :float (sqrt disc))
                  (declare hi :float (/ (+ qb root) qa))
                  (declare lo :float (/ (- qb root) qa))
                  (when (< hi lo)
                    (declare t0 :float hi)
                    (set hi lo)
                    (set lo t0))
                  (when (>= (+ r0 (* lo fdr)) 0.0) (set q lo) (set found 1))
                  (when (>= (+ r0 (* hi fdr)) 0.0) (set q hi) (set found 1)))))))))
   ;; A picture through coverage.  Parameters: the matrix from device to
   ;; source, then left, top, right, bottom of the source rectangle.
   (cons 'cv-image
         (list
          :buffers '(D M S) :push '(x y w h W off par alpha sw smooth)
          :local-size 64
          :body
          (apply
           #'nelisp-gpu-frame--area
           (apply
            #'nl-canvas-gpu--coverage
            (list
             (append
              '(when (> c 0)
                 (declare cx :float (+ (float px) 0.5))
                 (declare cy :float (+ (float py) 0.5))
                 (declare u :float (+ (+ (* (aref M par) cx)
                                         (* (aref M (+ par 2)) cy))
                                      (aref M (+ par 4))))
                 (declare v :float (+ (+ (* (aref M (+ par 1)) cx)
                                         (* (aref M (+ par 3)) cy))
                                      (aref M (+ par 5))))
                 (declare l :float (aref M (+ par 6)))
                 (declare t0 :float (aref M (+ par 7)))
                 (declare rr :float (aref M (+ par 8)))
                 (declare bb :float (aref M (+ par 9)))
                 (declare color :uint 0)
                 (when (= smooth 0)
                   (declare nu :float l)
                   (when (> u l) (set nu u))
                   (when (> nu rr) (set nu rr))
                   (declare nv :float t0)
                   (when (> v t0) (set nv v))
                   (when (> nv bb) (set nv bb))
                   (declare s0 :uint (bitcast-u
                                      (aref S (+ (* (uint nv) sw) (uint nu)))))
                   (set color (bor (<< s0 8) (>> s0 24))))
                 (when (= smooth 1)
                   ;; Shifted by one so that the conversion cannot be negative.
                   (declare su :float (+ (- u 0.5) 1.0))
                   (declare sv :float (+ (- v 0.5) 1.0))
                   (when (< su l) (set su l))
                   (when (> su (+ rr 2.0)) (set su (+ rr 2.0)))
                   (when (< sv t0) (set sv t0))
                   (when (> sv (+ bb 2.0)) (set sv (+ bb 2.0)))
                   (declare fu :uint (uint (* su 256.0)))
                   (declare fv :uint (uint (* sv 256.0)))
                   (declare tx :uint (& fu 255))
                   (declare ty :uint (& fv 255))
                   (declare ul :uint (uint l))
                   (declare ur :uint (uint rr))
                   (declare vt :uint (uint t0))
                   (declare vb :uint (uint bb))
                   (declare ua :uint ul)
                   (when (> (>> fu 8) (+ ul 1)) (set ua (- (>> fu 8) 1)))
                   (when (> ua ur) (set ua ur))
                   (declare ub :uint (>> fu 8))
                   (when (< ub ul) (set ub ul))
                   (when (> ub ur) (set ub ur))
                   (declare va :uint vt)
                   (when (> (>> fv 8) (+ vt 1)) (set va (- (>> fv 8) 1)))
                   (when (> va vb) (set va vb))
                   (declare vc :uint (>> fv 8))
                   (when (< vc vt) (set vc vt))
                   (when (> vc vb) (set vc vb))
                   (declare sr :uint 0)
                   (declare sg :uint 0)
                   (declare sbl :uint 0)
                   (declare sal :uint 0)
                   (for (k 0 4)
                     (declare ix :uint ua)
                     (declare kx :uint (- 256 tx))
                     (when (= (& k 1) 1) (set ix ub) (set kx tx))
                     (declare iy :uint va)
                     (declare ky :uint (- 256 ty))
                     (when (>= k 2) (set iy vc) (set ky ty))
                     (declare s1 :uint (bitcast-u (aref S (+ (* iy sw) ix))))
                     (declare wk :uint (* (* (>> s1 24) kx) ky))
                     (set sr (+ sr (* wk (& (>> s1 16) 255))))
                     (set sg (+ sg (* wk (& (>> s1 8) 255))))
                     (set sbl (+ sbl (* wk (& s1 255))))
                     (set sal (+ sal wk)))
                   (when (> sal 0)
                     (set color (bor (bor (<< (/ sr sal) 24) (<< (/ sg sal) 16))
                                     (bor (<< (/ sbl sal) 8)
                                          (/ (+ sal 32768) 65536)))))))
              nl-canvas-gpu--blend))))))
   ;; The layer S at lx, ly combined with D inside the area.
   (cons 'cv-composite
         (list
          :buffers '(D S M) :push '(x y w h W off lx ly lw lh fa fb clears)
          :local-size 64
          :body
          (apply
           #'nelisp-gpu-frame--area
           (append
            ;; lx and ly are biased by 2^20, since a layer may start outside.
            '((declare s :uint 0)
              (declare bx :uint (+ px 1048576))
              (declare by :uint (+ py 1048576))
              (when (>= bx lx)
                (when (< bx (+ lx lw))
                  (when (>= by ly)
                    (when (< by (+ ly lh))
                      (set s (bitcast-u
                              (aref S (+ (* (- by ly) lw) (- bx lx)))))))))
              (declare m :uint 255)
              (when (< off 4294967295)
                (declare mi :uint (+ (* j w) i))
                (set m (& (>> (bitcast-u (aref M (+ off (>> mi 2))))
                              (<< (& mi 3) 3))
                          255)))
              (declare go :uint clears)
              (when (> (>> s 24) 0) (set go 1))
              (when (= m 0) (set go 0)))
            (list (append '(when (= go 1)
                             (declare d :uint (bitcast-u (aref D p))))
                          (nl-canvas-gpu--porter-statements)
                          (nl-canvas-gpu--lerp-statements)
                          '((store (aref D p) (bitcast-f r)))))))))
   ;; Premultiplied planes, scaled by 255, one after another in P.
   (cons 'cv-planes
         '(:buffers (S P) :push (n) :local-size 256
           :body ((declare i :uint (gid-x))
                  (when (< i n)
                    (declare c :uint (bitcast-u (aref S i)))
                    (declare a :uint (>> c 24))
                    (store (aref P i) (bitcast-f (* (& (>> c 16) 255) a)))
                    (store (aref P (+ i n)) (bitcast-f (* (& (>> c 8) 255) a)))
                    (store (aref P (+ i (* 2 n))) (bitcast-f (* (& c 255) a)))
                    (store (aref P (+ i (* 3 n))) (bitcast-f (* 255 a)))))))
   (cons 'cv-box
         '(:buffers (S P) :push (total n w h column left right) :local-size 256
           :body ((declare q :uint (gid-x))
                  (when (< q total)
                    (declare at :uint (% q n))
                    (declare pos :uint (% at w))
                    (declare len :uint w)
                    (declare step :uint 1)
                    (when (= column 1)
                      (set pos (/ at w))
                      (set len h)
                      (set step w))
                    (declare base :uint (- q (* pos step)))
                    (declare sum :uint 0)
                    (declare size :uint (+ (+ left right) 1))
                    (for (k 0 size)
                      (declare r :uint (+ pos k))
                      (when (>= r left)
                        (when (< (- r left) len)
                          (set sum (+ sum (bitcast-u
                                           (aref S (+ base (* (- r left) step)))))))))
                    (store (aref P q)
                           (bitcast-f (/ (+ sum (>> size 1)) size)))))))
   ;; The picture S over the opaque colour BG, rounded as `nl-canvas-image' does.
   (cons 'cv-show
         (let ((channel (lambda (name shift)
                          `((declare ,name :uint
                                     (+ (+ (* (% (>> c ,shift) 256) a)
                                           (* (% (>> bg ,shift) 256) (- 255 a)))
                                        128))
                            (set ,name (>> (+ ,name (>> ,name 8)) 8))))))
           (list :buffers '(S P) :push '(n bg) :local-size 64
                 :body `((declare i :uint (gid-x))
                         (when (< i n)
                           (declare c :uint (bitcast-u (aref S i)))
                           (declare a :uint (>> c 24))
                           ,@(funcall channel 'r 16)
                           ,@(funcall channel 'g 8)
                           ,@(funcall channel 'b 0)
                           (store (aref P i)
                                  (bitcast-f (bor (bor (<< 255 24) (<< r 16))
                                                  (bor (<< g 8) b)))))))))
   (cons 'cv-unplanes
         '(:buffers (P D) :push (n) :local-size 256
           :body ((declare i :uint (gid-x))
                  (when (< i n)
                    (declare wa :uint (bitcast-u (aref P (+ i (* 3 n)))))
                    (declare a :uint (/ (+ wa 127) 255))
                    (declare r :uint 0)
                    (when (> a 0)
                      (declare hf :uint (/ wa 2))
                      (declare cr :uint
                               (/ (+ (* (bitcast-u (aref P i)) 255) hf) wa))
                      (when (> cr 255) (set cr 255))
                      (declare cg :uint
                               (/ (+ (* (bitcast-u (aref P (+ i n))) 255) hf) wa))
                      (when (> cg 255) (set cg 255))
                      (declare cb :uint
                               (/ (+ (* (bitcast-u (aref P (+ i (* 2 n)))) 255) hf)
                                  wa))
                      (when (> cb 255) (set cb 255))
                      (when (> a 255) (set a 255))
                      (set r (bor (bor (<< a 24) (<< cr 16)) (bor (<< cg 8) cb))))
                    (store (aref D i) (bitcast-f r)))))))
  "Kernels of the canvas back end, in the form of `nelisp-gpu-kernels'.")

(defun nl-canvas-gpu--register ()
  (dolist (kernel nl-canvas-gpu--kernels)
    (unless (assq (car kernel) nelisp-gpu-kernels)
      (setq nelisp-gpu-kernels (append nelisp-gpu-kernels (list kernel))))))

;;;; State

(cl-defstruct (nl-canvas-gpu--state (:constructor nl-canvas-gpu--state-make)
                                    (:copier nil))
  canvas handle where (tick 0)
  ;; A buffer for the picture over a background, made when first wanted.
  shown
  ;; How often the picture was wanted on the CPU.
  (reads 0))

(defconst nl-canvas-gpu--none 4294967295
  "Offset meaning that there is no coverage.")

(defvar nl-canvas-gpu--usable 'unknown)
(defvar nl-canvas-gpu--process nil "The server holding the buffers.")
(defvar nl-canvas-gpu--pending nil "Dispatches to submit, newest first.")
(defvar nl-canvas-gpu--count 0)
(defvar nl-canvas-gpu--data nil "Strings of the upload buffer, newest first.")
(defvar nl-canvas-gpu--coverage-scratch 0 "Words of reusable batch scratch.")
(defvar nl-canvas-gpu--coverage-kernels nil "Whether the coverage kernels compiled.")
(defvar nl-canvas-gpu--words 0 "Length of the upload buffer in words.")
(defvar nl-canvas-gpu--temps nil "Handles to free after the next submission.")
(defvar nl-canvas-gpu--temp-count 0)
(defvar nl-canvas-gpu--states nil "States of the canvases on the GPU.")
(defvar nl-canvas-gpu--sources nil
  "Uploaded CPU pictures, as (PIXELS COPY HANDLE . TICK).")
(defvar nl-canvas-gpu--clock 0)
(defvar nl-canvas-gpu--luts nil "Alist (LUT . BYTES) of gradient tables.")
(defvar nl-canvas-gpu--fallbacks nil "Alist (REASON . COUNT).")
(defvar nl-canvas-gpu--submissions 0)
(defvar nl-canvas-gpu--draws 0 "Dispatches queued for the GPU.")

(defun nl-canvas-gpu-stats ()
  "Return the counts of batches and of operations done on the CPU."
  (list :submissions nl-canvas-gpu--submissions
        :draws nl-canvas-gpu--draws
        :fallbacks (copy-tree nl-canvas-gpu--fallbacks)))

(defun nl-canvas-gpu-reset-stats ()
  "Forget the counts of `nl-canvas-gpu-stats'."
  (setq nl-canvas-gpu--fallbacks nil
        nl-canvas-gpu--submissions 0
        nl-canvas-gpu--draws 0))

(defun nl-canvas-gpu--fallback (reason)
  "Count REASON and return nil."
  (let ((cell (assq reason nl-canvas-gpu--fallbacks)))
    (if cell
        (setcdr cell (1+ (cdr cell)))
      (push (cons reason 1) nl-canvas-gpu--fallbacks)))
  nil)

(defun nl-canvas-gpu--state (canvas)
  (let ((b (nl-canvas--canvas-backend canvas)))
    ;; Other backends have states of their own.
    (and b (eq (nl-canvas--backend-sync b) #'nl-canvas-gpu--sync)
         (nl-canvas--backend-data b))))

(defun nl-canvas-gpu--lose (err)
  "Give up the server after ERR: every canvas goes on as an ordinary one."
  (dolist (s nl-canvas-gpu--states)
    (setf (nl-canvas--canvas-backend (nl-canvas-gpu--state-canvas s)) nil))
  (setq nl-canvas-gpu--states nil
        nl-canvas-gpu--sources nil
        nl-canvas-gpu--pending nil
        nl-canvas-gpu--data nil
        nl-canvas-gpu--temps nil
        nl-canvas-gpu--count 0
        nl-canvas-gpu--words 0
        nl-canvas-gpu--coverage-scratch 0
        nl-canvas-gpu--temp-count 0
        nl-canvas-gpu--process nil
        nl-canvas-gpu--usable 'unknown)
  (ignore-errors (nelisp-gpu-server-stop))
  (nl-canvas--error 'gpu-lost
                    "the GPU server failed; canvases are ordinary now, draw them again (%s)"
                    (error-message-string err)))

(defmacro nl-canvas-gpu--guard (&rest body)
  "Run BODY, which talks to the server."
  `(condition-case err
       (progn
         (unless (and (eq nl-canvas-gpu--process nelisp-gpu--server-proc)
                      (process-live-p nelisp-gpu--server-proc))
           (error "no server"))
         ,@body)
     (error (nl-canvas-gpu--lose err))))

(defun nl-canvas-gpu-flush ()
  "Submit the collected drawing."
  (when (or nl-canvas-gpu--pending nl-canvas-gpu--temps)
    (nl-canvas-gpu--guard
     (when nl-canvas-gpu--pending
       (let ((data (and nl-canvas-gpu--data
                        (nelisp-gpu-server-upload-bytes-file
                         (apply #'concat (nreverse nl-canvas-gpu--data)))))
             (slots nil) (count 0) (disps nil))
         (dolist (d (nreverse nl-canvas-gpu--pending))
           (let ((indices nil))
             (dolist (h (nth 1 d))
               (when (eq h :data) (setq h data))
               ;; A kernel may bind the upload buffer without reading it.
               (unless h (setq h (nth 0 (nth 1 d))))
               (push (or (cdr (assq h slots))
                         (progn (push (cons h count) slots)
                                (setq count (1+ count))
                                (1- count)))
                     indices))
             (push (list (nth 0 d) (nreverse indices) (nth 2 d) (nth 3 d))
                   disps)))
         (nelisp-gpu-server-batch
          (mapcar (lambda (s)
                    (if (eq (car s) :coverage-scratch)
                        (cons 'tmp nl-canvas-gpu--coverage-scratch)
                      (list 'res (car s) 0)))
                  (nreverse slots))
          (nreverse disps))
         (when data (nelisp-gpu-server-free data))
         (setq nl-canvas-gpu--submissions (1+ nl-canvas-gpu--submissions))))
     (mapc #'nelisp-gpu-server-free nl-canvas-gpu--temps))
    (setq nl-canvas-gpu--pending nil
          nl-canvas-gpu--data nil
          nl-canvas-gpu--temps nil
          nl-canvas-gpu--count 0
          nl-canvas-gpu--words 0
          nl-canvas-gpu--coverage-scratch 0
          nl-canvas-gpu--temp-count 0)))

(defun nl-canvas-gpu--queue (kernel handles push items &optional local)
  "Collect a dispatch of KERNEL over ITEMS with workgroups of LOCAL."
  (setq local (or local 64))
  (push (list kernel handles push (/ (+ items local -1) local))
        nl-canvas-gpu--pending)
  (setq nl-canvas-gpu--count (1+ nl-canvas-gpu--count)
        nl-canvas-gpu--draws (1+ nl-canvas-gpu--draws)))

(defun nl-canvas-gpu--limit ()
  "Submit when enough has been collected.  Called between operations."
  (when (or (>= nl-canvas-gpu--count nl-canvas-gpu-batch-limit)
            (>= (* 4 nl-canvas-gpu--words) nl-canvas-gpu--upload-limit)
            (> nl-canvas-gpu--temp-count 500))
    (nl-canvas-gpu-flush)))

(defun nl-canvas-gpu--append (bytes)
  "Add BYTES to the upload buffer and return their offset in words."
  (let ((rest (% (length bytes) 4))
        (at nl-canvas-gpu--words))
    (unless (= rest 0)
      (setq bytes (concat bytes (make-string (- 4 rest) 0))))
    (push bytes nl-canvas-gpu--data)
    (setq nl-canvas-gpu--words (+ at (/ (length bytes) 4)))
    at))

(defun nl-canvas-gpu--floats (numbers)
  (apply #'concat
         (mapcar (lambda (v)
                   (nelisp-gpu--u32-bytes (nelisp-gpu--f32-bits (float v))))
                 numbers)))

(defun nl-canvas-gpu--temp (handle)
  "Free HANDLE after the next submission; return it."
  (push handle nl-canvas-gpu--temps)
  (setq nl-canvas-gpu--temp-count (1+ nl-canvas-gpu--temp-count))
  handle)

;;;; Moving pixels

(defun nl-canvas-gpu--bytes (pixels)
  "Return PIXELS, a vector of #xRRGGBBAA, as B G R A bytes."
  (let* ((n (length pixels))
         (bytes (make-string (* 4 n) 0))
         (i 0) (o 0))
    (while (< i n)
      (let ((p (aref pixels i)))
        (unless (= p 0)
          (aset bytes o (logand (ash p -8) 255))
          (aset bytes (+ o 1) (logand (ash p -16) 255))
          (aset bytes (+ o 2) (ash p -24))
          (aset bytes (+ o 3) (logand p 255))))
      (setq i (1+ i) o (+ o 4)))
    bytes))

(defun nl-canvas-gpu--unbytes (bytes pixels)
  "Store the B G R A BYTES in the vector PIXELS."
  (let ((n (length pixels))
        (i 0) (o 0))
    (while (< i n)
      (aset pixels i (logior (ash (aref bytes (+ o 2)) 24)
                             (ash (aref bytes (+ o 1)) 16)
                             (ash (aref bytes o) 8)
                             (aref bytes (+ o 3))))
      (setq i (1+ i) o (+ o 4)))))

(defun nl-canvas-gpu--upload (pixels)
  (nl-canvas-gpu--guard
   (nelisp-gpu-server-upload-bytes-file (nl-canvas-gpu--bytes pixels))))

(defun nl-canvas-gpu--read (state offset count)
  "Return COUNT pixels from OFFSET of the buffer of STATE as bytes."
  (nl-canvas-gpu-flush)
  (nl-canvas-gpu--guard
   (nelisp-gpu-server-read-file (nl-canvas-gpu--state-handle state)
                                offset count)))

(defun nl-canvas-gpu--touch (state)
  (setf (nl-canvas-gpu--state-tick state)
        (setq nl-canvas-gpu--clock (1+ nl-canvas-gpu--clock))))

(defun nl-canvas-gpu--size (canvas)
  (* (nl-canvas--canvas-width canvas) (nl-canvas--canvas-height canvas)))

(defun nl-canvas-gpu--state-bytes (state)
  "The GPU memory which STATE holds."
  (* (if (nl-canvas-gpu--state-shown state) 8 4)
     (nl-canvas-gpu--size (nl-canvas-gpu--state-canvas state))))

(defun nl-canvas-gpu--drop (state)
  "Take STATE off the GPU without reading it."
  (when (nl-canvas-gpu--state-shown state)
    (nl-canvas-gpu--temp (nl-canvas-gpu--state-shown state))
    (setf (nl-canvas-gpu--state-shown state) nil))
  (when (nl-canvas-gpu--state-handle state)
    (nl-canvas-gpu--temp (nl-canvas-gpu--state-handle state))
    (setf (nl-canvas-gpu--state-handle state) nil))
  (setq nl-canvas-gpu--states (delq state nl-canvas-gpu--states)))

(defun nl-canvas-gpu--room (bytes keep)
  "Remove the least recently used buffers until BYTES more fit; spare KEEP."
  (let ((used (+ bytes
                 (cl-loop for s in nl-canvas-gpu--states
                          sum (nl-canvas-gpu--state-bytes s))
                 (cl-loop for e in nl-canvas-gpu--sources
                          sum (* 4 (length (car e)))))))
    (while (and (> used nl-canvas-gpu-memory-limit)
                (let (state source)
                  (dolist (s nl-canvas-gpu--states)
                    (unless (or (memq s keep)
                                (and state (< (nl-canvas-gpu--state-tick state)
                                              (nl-canvas-gpu--state-tick s))))
                      (setq state s)))
                  (dolist (e nl-canvas-gpu--sources)
                    (unless (and source (< (cdddr source) (cdddr e)))
                      (setq source e)))
                  (cond
                   ((and source (or (null state)
                                    (< (cdddr source)
                                       (nl-canvas-gpu--state-tick state))))
                    (nl-canvas-gpu--temp (nth 2 source))
                    (setq nl-canvas-gpu--sources (delq source nl-canvas-gpu--sources)
                          used (- used (* 4 (length (car source))))))
                   (state
                    (setq used (- used (nl-canvas-gpu--state-bytes state)))
                    (nl-canvas-gpu--sync (nl-canvas-gpu--state-canvas state) nil)
                    (nl-canvas-gpu--drop state)
                    (setf (nl-canvas-gpu--state-where state) 'cpu))))))))

(defun nl-canvas-gpu--handle (canvas &rest keep)
  "Return the buffer of CANVAS, current, and mark the GPU as ahead.
The canvases KEEP must stay on the GPU."
  (let ((state (nl-canvas-gpu--state canvas)))
    (nl-canvas-gpu--touch state)
    (when (or (null (nl-canvas-gpu--state-handle state))
              (eq (nl-canvas-gpu--state-where state) 'cpu))
      (unless (memq state nl-canvas-gpu--states)
        (nl-canvas-gpu--room (* 4 (nl-canvas-gpu--size canvas))
                             (mapcar #'nl-canvas-gpu--state (cons canvas keep)))
        (push state nl-canvas-gpu--states))
      (let ((old (nl-canvas-gpu--state-handle state)))
        (setf (nl-canvas-gpu--state-handle state)
              (nl-canvas-gpu--upload (nl-canvas--canvas-pixels canvas)))
        (when old (nl-canvas-gpu--temp old))))
    (setf (nl-canvas-gpu--state-where state) 'gpu)
    (nl-canvas-gpu--state-handle state)))

(defun nl-canvas-gpu--overwritten (canvas)
  "Like `nl-canvas-gpu--handle' when everything is about to be replaced."
  (let ((state (nl-canvas-gpu--state canvas)))
    (when (nl-canvas-gpu--state-handle state)
      (setf (nl-canvas-gpu--state-where state) 'gpu))
    (nl-canvas-gpu--handle canvas)))

(defun nl-canvas-gpu--sync (canvas write)
  (let ((state (nl-canvas-gpu--state canvas)))
    (when (eq (nl-canvas-gpu--state-where state) 'gpu)
      (nl-canvas-gpu--unbytes
       (nl-canvas-gpu--read state 0 (nl-canvas-gpu--size canvas))
       (nl-canvas--canvas-pixels canvas))
      (nl-canvas-gpu--fallback 'read-back)
      (nl-canvas-gpu-note-read canvas)
      (setf (nl-canvas-gpu--state-where state) 'both))
    (when write
      (setf (nl-canvas-gpu--state-where state) 'cpu))))

(defun nl-canvas-gpu--discard (canvas)
  (setf (nl-canvas-gpu--state-where (nl-canvas-gpu--state canvas)) 'cpu))

(defun nl-canvas-gpu--source (image &rest keep)
  "Return the buffer holding the picture IMAGE, uploading it when needed."
  (if (nl-canvas-gpu--state image)
      (let ((state (nl-canvas-gpu--state image)))
        (if (eq (nl-canvas-gpu--state-where state) 'gpu)
            (nl-canvas-gpu--state-handle state)
          ;; Upload once, and remember that both copies agree.
          (prog1 (apply #'nl-canvas-gpu--handle image keep)
            (setf (nl-canvas-gpu--state-where state) 'both))))
    ;; Another back end may hold the newer picture.
    (let* ((pixels (nl-canvas--peek image))
           (entry (assq pixels nl-canvas-gpu--sources)))
      (when (and entry (not (equal (nth 1 entry) pixels)))
        (nl-canvas-gpu--temp (nth 2 entry))
        (setq nl-canvas-gpu--sources (delq entry nl-canvas-gpu--sources)
              entry nil))
      (unless entry
        (nl-canvas-gpu--room (* 4 (length pixels))
                             (mapcar #'nl-canvas-gpu--state keep))
        (setq entry (cl-list* pixels (copy-sequence pixels)
                              (nl-canvas-gpu--upload pixels) 0))
        (push entry nl-canvas-gpu--sources))
      (setcdr (cddr entry) (setq nl-canvas-gpu--clock (1+ nl-canvas-gpu--clock)))
      (nth 2 entry))))

;;;; Drawing

(defun nl-canvas-gpu--word (color)
  "Turn #xRRGGBBAA into #xAARRGGBB."
  (logior (ash (logand color 255) 24) (ash color -8)))

(defun nl-canvas-gpu--fill (canvas rect color)
  (let* ((left (aref rect 0)) (top (aref rect 1))
         (w (- (aref rect 2) left)) (h (- (aref rect 3) top))
         (width (nl-canvas--canvas-width canvas)))
    (when (and (> w 0) (> h 0))
      (let ((d (if (and (= w width) (= h (nl-canvas--canvas-height canvas)))
                   (nl-canvas-gpu--overwritten canvas)
                 (nl-canvas-gpu--handle canvas))))
        (nl-canvas-gpu--queue
         'cv-fill (list d) (list left top w h (nl-canvas-gpu--word color) width)
         (* w h))
        (nl-canvas-gpu--limit)))
    t))

(defun nl-canvas-gpu--rect-of (polygons)
  "Return [L T R B] when POLYGONS are one upright rectangle of whole pixels."
  (when (and polygons (null (cdr polygons)) (= (length (car polygons)) 8))
    (let ((v (car polygons)))
      (when (or (and (= (aref v 0) (aref v 2)) (= (aref v 4) (aref v 6))
                     (= (aref v 1) (aref v 7)) (= (aref v 3) (aref v 5)))
                (and (= (aref v 1) (aref v 3)) (= (aref v 5) (aref v 7))
                     (= (aref v 0) (aref v 6)) (= (aref v 2) (aref v 4))))
        (when (cl-every (lambda (n) (= n (round n))) v)
          (vector (round (min (aref v 0) (aref v 4)))
                  (round (min (aref v 1) (aref v 5)))
                  (round (max (aref v 0) (aref v 4)))
                  (round (max (aref v 1) (aref v 5)))))))))

(defun nl-canvas-gpu--edge-data (polygons bounds x y h)
  "Pack edges with the rasterizer's double-precision setup.
Return (COUNT . BYTES), or nil when a fixed-point crossing cannot fit.
The initial and final active crossings bound the entire integer
progression, so modular uint32 arithmetic on the device is exact."
  (let* ((top (aref bounds 1))
         (bottom (min (aref bounds 3) (+ y h)))
         (samples nl-canvas--samples)
         (buckets (make-vector (- bottom top) nil))
         (first (* y samples))
         (origin (* x 65536))
         (count 0)
         (words nil))
    (catch 'unsupported
      (dolist (poly polygons)
        (nl-canvas--add-edges buckets poly top bottom))
      (dotimes (r (length buckets))
        (dolist (e (aref buckets r))
          (let ((s0 (max first (aref e 0)))
                (s1 (aref e 1))
                (dx (aref e 3)))
            (when (< s0 s1)
              (let* ((start (+ (- (aref e 2) origin)
                               (* (- s0 (aref e 0)) dx)))
                     (end (+ start (* (- s1 s0 1) dx))))
                (unless (and (<= -2147483648 start 2147483647)
                             (<= -2147483648 end 2147483647)
                             (< count nl-canvas-gpu--coverage-edge-limit))
                  (throw 'unsupported nil))
                (setq count (1+ count))
                (push (nelisp-gpu--u32-bytes (- s0 first)) words)
                (push (nelisp-gpu--u32-bytes (- s1 first)) words)
                (push (nelisp-gpu--u32-bytes (+ start 2147483648)) words)
                (push (nelisp-gpu--u32-bytes dx) words)
                (push (nelisp-gpu--u32-bytes (if (> (aref e 4) 0) 1 0)) words))))))
      (cons count (apply #'concat (nreverse words))))))

(defun nl-canvas-gpu--mask-bytes (mask width x y w h)
  "Copy only the portion of MASK consumed by the coverage kernel."
  (let ((rows nil)
        (shape (car (gethash mask nl-canvas--mask-shapes)))
        (cache (make-hash-table :test 'eq)))
    (dotimes (row h)
      (let* ((source (and shape (aref shape (+ row y))))
             (p (if source x (+ (* (+ row y) width) x)))
             (bytes (and source (gethash source cache))))
        (unless bytes
          (setq bytes (apply #'unibyte-string
                             (append (substring (or source mask) p (+ p w)) nil)))
          (when source (puthash source bytes cache)))
        (push bytes rows)))
    (apply #'concat (nreverse rows))))

(defun nl-canvas-gpu--gpu-cover (polygons evenodd bounds width mask x y w h)
  "Queue byte-exact coverage; return the upload word offset, or nil."
  (let* ((pixels (* w h))
         (samples nl-canvas--samples)
         (shape (and mask (gethash mask nl-canvas--mask-shapes)))
         (solid (and shape (cdr shape))))
    (when (and solid (<= (aref solid 0) x) (<= (aref solid 1) y)
               (>= (aref solid 2) (+ x w)) (>= (aref solid 3) (+ y h)))
      (setq mask nil))
    (cond
     ((< pixels nl-canvas-gpu-coverage-min-pixels)
      (nl-canvas-gpu--fallback 'coverage-small))
     ((not nl-canvas-gpu--coverage-kernels)
      (nl-canvas-gpu--fallback 'coverage-kernel))
     ((and mask (not shape)
           (or (not nl-canvas-gpu-coverage-uncached-mask-min-edges)
               (< (cl-loop for poly in polygons sum (/ (length poly) 2))
                  nl-canvas-gpu-coverage-uncached-mask-min-edges)))
      (nl-canvas-gpu--fallback 'coverage-mask-cost))
     ((or (<= w 0) (<= h 0) (> w 32767) (> pixels (* 4 64 65535))
          (> (* h samples) (* 64 65535))
          (< x (aref bounds 0)) (< y (aref bounds 1))
          (> (+ x w) (aref bounds 2)) (> (+ y h) (aref bounds 3)))
      (nl-canvas-gpu--fallback 'coverage-size))
     (t
      (let* ((data (nl-canvas-gpu--edge-data polygons bounds x y h))
             (n (car data))
             (scratch (and n (* h samples (1+ n))))
             (bytes (and n (+ (length (cdr data)) (* 4 (/ (+ pixels 3) 4))
                              (if mask (* 4 (/ (+ pixels 3) 4)) 0)))))
        (cond
         ((not data) (nl-canvas-gpu--fallback 'coverage-edges))
         ((or (> scratch nl-canvas-gpu--coverage-scratch-limit)
              (> (+ (* 4 nl-canvas-gpu--words) bytes)
                 nl-canvas-gpu--upload-limit)
              (> (+ nl-canvas-gpu--count 3) nl-canvas-gpu-batch-limit))
          (nl-canvas-gpu--fallback 'coverage-buffer))
         (t
          (let* ((edges (nl-canvas-gpu--append (cdr data)))
                 (clip (if mask (nl-canvas-gpu--append
                                 (nl-canvas-gpu--mask-bytes mask width x y w h))
                         nl-canvas-gpu--none))
                 (out (nl-canvas-gpu--append (make-string pixels 0))))
            (setq nl-canvas-gpu--coverage-scratch
                  (max scratch nl-canvas-gpu--coverage-scratch))
            (nl-canvas-gpu--queue
             'cv-crossings '(:data :coverage-scratch)
             (list edges n w h samples (if evenodd 1 0)) (* h samples))
            (nl-canvas-gpu--queue
             'cv-coverage '(:data :coverage-scratch)
             (list out clip n w h samples) (/ (+ pixels 3) 4))
            out))))))))

(defun nl-canvas-gpu--cover (canvas polygons evenodd)
  "Return (X Y W H OFFSET) covering POLYGONS inside the clip of CANVAS, or nil."
  (let* ((bounds (nl-canvas--clip-bounds canvas))
         (mask (nl-canvas--state-mask (nl-canvas--st canvas)))
         (width (nl-canvas--canvas-width canvas))
         (rect (and (not mask) (nl-canvas-gpu--rect-of polygons)))
         (box (or rect (nl-canvas--bounds-of polygons))))
    (when box
      (let* ((x (max (aref bounds 0) (floor (max (aref box 0) -1e9))))
             (y (max (aref bounds 1) (floor (max (aref box 1) -1e9))))
             (w (- (min (aref bounds 2) (ceiling (min (aref box 2) 1e9))) x))
             (h (- (min (aref bounds 3) (ceiling (min (aref box 3) 1e9))) y)))
        (when (and (> w 0) (> h 0))
          (if rect
              (list x y w h nl-canvas-gpu--none)
            (list x y w h
                  (or (nl-canvas-gpu--gpu-cover
                       polygons evenodd bounds width mask x y w h)
                      (nl-canvas-gpu--append
                       (nl-canvas-gpu--coverage-bytes
                        polygons evenodd bounds width mask x y w h))))))))))

(defvar nl-canvas-gpu--coverage-cache (make-hash-table :test 'equal)
  "Bounded cache of small, unclipped coverage images.")

(defun nl-canvas-gpu--coverage-bytes (polygons evenodd bounds width mask x y w h)
  "Reuse coverage for a repeated small shape inside the solid clip."
  (let* ((shape (and mask (gethash mask nl-canvas--mask-shapes)))
         (solid (and shape (cdr shape))))
    (when (and solid (<= (aref solid 0) x) (<= (aref solid 1) y)
               (>= (aref solid 2) (+ x w)) (>= (aref solid 3) (+ y h)))
      (setq mask nil))
    (if (and (not mask) (<= (* w h) 4096)
             (<= (cl-loop for poly in polygons sum (length poly)) 2048))
        (let* ((key (list polygons evenodd bounds x y w h nl-canvas--samples))
               (hit (gethash key nl-canvas-gpu--coverage-cache)))
          (or hit
              (let ((bytes (nl-canvas-gpu--coverage-of
                            polygons evenodd bounds width nil x y w h)))
                (when (>= (hash-table-count nl-canvas-gpu--coverage-cache) 256)
                  (clrhash nl-canvas-gpu--coverage-cache))
                (puthash key bytes nl-canvas-gpu--coverage-cache)
                bytes)))
      (nl-canvas-gpu--coverage-of polygons evenodd bounds width mask x y w h))))

(defun nl-canvas-gpu--coverage-of (polygons evenodd bounds width mask x y w h)
  "The coverage bytes of POLYGONS in the rectangle X Y W H, times MASK.
Machine code makes them when nl-canvas-native is installed."
  (or (and (not mask) (fboundp 'nl-canvas-native-coverage)
           (nl-canvas-native-coverage polygons evenodd x y w h
                                      (aref bounds 1)))
      (nl-canvas-gpu--lisp-coverage-of
       polygons evenodd bounds width mask x y w h)))

(defun nl-canvas-gpu--lisp-coverage-of (polygons evenodd bounds width mask x y w h)
  "`nl-canvas-gpu--coverage-of' in Lisp."
  (let* ((cover (make-string (* w h) 0))
         (shape (and mask (gethash mask nl-canvas--mask-shapes)))
         (solid (and shape (cdr shape)))
         ;; Narrow spans rarely contain a run longer than eight cells.
         ;; In those cases the dense rasterizer avoids sorting the cells.
         (lines (and (> w 16) (make-vector 256 nil)))
         (put (lambda (row from to cov value)
                ;; The pixels FROM below TO, of COV or else all VALUE.
                (let ((at (+ (* (- row y) w) (- from x)))
                      (base (* row width)))
                  (while (< from to)
                    (let ((c (if cov (aref cov from) value)))
                      (when mask
                        (setq c (/ (+ (* c (aref mask (+ base from))) 127) 255)))
                      (unless (= c 0) (aset cover at c)))
                    (setq from (1+ from) at (1+ at)))))))
    (nl-canvas--raster
     polygons evenodd bounds width
     (lambda (row from to cov)
       (when (and (>= row y) (< row (+ y h)))
         (funcall put row (max from x) (min to (+ x w)) cov nil)))
     (and lines
          (lambda (row from to value)
            (when (and (>= row y) (< row (+ y h)))
              (setq from (max from x) to (min to (+ x w)))
              ;; The part which the mask leaves alone is copied as a whole.
              (let ((a from) (b from))
                (cond ((not mask) (setq b to))
                      ((and solid (>= row (aref solid 1)) (< row (aref solid 3)))
                       (setq a (max from (min to (aref solid 0)))
                             b (max a (min to (aref solid 2))))))
                (funcall put row from a nil value)
                (when (< a b)
                  (let ((line (or (aref lines value)
                                  (aset lines value (fillarray (make-string w 0) value)))))
                    (store-substring cover (+ (* (- row y) w) (- a x))
                                     (substring line 0 (- b a)))))
                (funcall put row (max a b) to nil value))))))
    cover))

(defun nl-canvas-gpu--lut (lut)
  (or (cdr (assq lut nl-canvas-gpu--luts))
      (let ((bytes (apply #'concat
                          (mapcar #'nelisp-gpu--u32-bytes (append lut nil)))))
        (when (> (length nl-canvas-gpu--luts) 32)
          (setq nl-canvas-gpu--luts nil))
        (push (cons lut bytes) nl-canvas-gpu--luts)
        bytes)))

(defun nl-canvas-gpu--gradient-parameters (canvas style)
  "Return (KERNEL . FLOATS) for the gradient STYLE, or nil when it draws nothing."
  (let ((inv (nl-canvas--invert (nl-canvas--state-matrix (nl-canvas--st canvas))))
        (c (nl-canvas--gradient-coords style)))
    (when (and inv (nl-canvas--gradient-stops style))
      (if (eq (nl-canvas--gradient-kind style) 'radial)
          (list 'cv-radial
                (aref inv 0) (aref inv 1) (aref inv 2) (aref inv 3)
                (aref inv 4) (aref inv 5)
                (nth 0 c) (nth 1 c) (nth 2 c)
                (- (nth 3 c) (nth 0 c)) (- (nth 4 c) (nth 1 c))
                (- (nth 5 c) (nth 2 c)))
        (let* ((x0 (nth 0 c)) (y0 (nth 1 c))
               (dx (- (nth 2 c) x0)) (dy (- (nth 3 c) y0))
               (d2 (float (+ (* dx dx) (* dy dy)))))
          (when (> d2 0)
            (list 'cv-linear
                  (/ (+ (* (- (aref inv 4) x0) dx) (* (- (aref inv 5) y0) dy)) d2)
                  (/ (+ (* (aref inv 0) dx) (* (aref inv 1) dy)) d2)
                  (/ (+ (* (aref inv 2) dx) (* (aref inv 3) dy)) d2))))))))

(defun nl-canvas-gpu--paint (canvas polygons evenodd style)
  (cond
   ((nl-canvas--pattern-p style) (nl-canvas-gpu--fallback 'pattern))
   ((and (not (integerp style)) (eq (nl-canvas--gradient-kind style) 'conic))
    (nl-canvas-gpu--fallback 'conic))
   (t
    (let ((gradient (and (not (integerp style))
                         (nl-canvas-gpu--gradient-parameters canvas style))))
      (when (or (integerp style) gradient)
        (let ((alpha (nl-canvas--state-alpha (nl-canvas--st canvas)))
              (width (nl-canvas--canvas-width canvas))
              (d (nl-canvas-gpu--handle canvas))
              (area (nl-canvas-gpu--cover canvas polygons evenodd)))
          (when area
            (cl-destructuring-bind (x y w h off) area
              (if gradient
                  (let ((par (nl-canvas-gpu--append
                              (nl-canvas-gpu--floats (cdr gradient)))))
                    (nl-canvas-gpu--append
                     (nl-canvas-gpu--lut (nl-canvas--lut style)))
                    (nl-canvas-gpu--queue
                     (car gradient) (list d :data)
                     (list x y w h width off par alpha) (* w h)))
                (nl-canvas-gpu--queue
                 'cv-solid (list d (if (= off nl-canvas-gpu--none) d :data))
                 (list x y w h width off style alpha) (* w h))))
            (nl-canvas-gpu--limit))))
      t))))

(defun nl-canvas-gpu--picture (canvas image sx sy sw sh dx dy dw dh)
  (let* ((st (nl-canvas--st canvas))
         (full (nl-canvas--multiply
                (nl-canvas--multiply (nl-canvas--state-matrix st)
                                     (/ dw (float sw)) 0.0 0.0 (/ dh (float sh))
                                     (float dx) (float dy))
                1.0 0.0 0.0 1.0 (- (float sx)) (- (float sy))))
         (inv (nl-canvas--invert full))
         (smooth (nl-canvas--state-smoothing st))
         (iw (nl-canvas--canvas-width image))
         (ih (nl-canvas--canvas-height image))
         (left (floor sx)) (top (floor sy))
         (right (1- (ceiling (+ sx sw)))) (bottom (1- (ceiling (+ sy sh))))
         (sq-x (and inv (+ (expt (aref full 0) 2) (expt (aref full 1) 2))))
         (sq-y (and inv (+ (expt (aref full 2) 2) (expt (aref full 3) 2)))))
    (cond
     ((not inv) t)
     ((and smooth (< sq-x 0.25) (< sq-y 0.25) (> iw 1) (> ih 1))
      (nl-canvas-gpu--fallback 'picture-reduction))
     ((and smooth (eq (nl-canvas--state-smoothing-quality st) 'high)
           (>= sq-x 1.0001) (>= sq-y 1.0001))
      (nl-canvas-gpu--fallback 'picture-cubic))
     ((not (and (>= left 0) (>= top 0) (< right iw) (< bottom ih)
                (<= left right) (<= top bottom)))
      (nl-canvas-gpu--fallback 'picture-outside))
     (t
      (let* ((width (nl-canvas--canvas-width canvas))
             (d (nl-canvas-gpu--handle canvas image))
             (source (nl-canvas-gpu--source image canvas))
             (corner (lambda (x y)
                       (let ((q (nl-canvas--device canvas x y)))
                         (list (car q) (cdr q)))))
             area)
        ;; Drawing a picture onto itself must read the old pixels.
        (when (eq image canvas)
          (let ((copy (nl-canvas-gpu--temp
                       (nl-canvas-gpu--guard
                        (nelisp-gpu-server-alloc (* iw ih))))))
            (nl-canvas-gpu--queue
             'cv-composite (list copy d copy)
             (list 0 0 iw ih iw nl-canvas-gpu--none 1048576 1048576 iw ih 1 0 1) (* iw ih))
            (setq source copy)))
        (setq area (nl-canvas-gpu--cover
                    canvas
                    (list (vconcat (funcall corner dx dy)
                                   (funcall corner (+ dx dw) dy)
                                   (funcall corner (+ dx dw) (+ dy dh))
                                   (funcall corner dx (+ dy dh))))
                    nil))
        (when area
          (cl-destructuring-bind (x y w h off) area
            (let ((par (nl-canvas-gpu--append
                        (nl-canvas-gpu--floats
                         (append inv (list left top right bottom))))))
              (nl-canvas-gpu--queue
               'cv-image (list d :data source)
               (list x y w h width off par (nl-canvas--state-alpha st) iw
                     (if smooth 1 0))
               (* w h))))
          (nl-canvas-gpu--limit))
        t)))))

(defun nl-canvas-gpu--composite (canvas layer lx ly mode)
  (let ((factors (cdr (assq mode nl-canvas--porter-duff))))
    (if (not factors)
        (nl-canvas-gpu--fallback 'blend-mode)
      (let* ((st (nl-canvas--st canvas))
             (width (nl-canvas--canvas-width canvas))
             (mask (nl-canvas--state-mask st))
             (bounds (nl-canvas--clip-bounds canvas))
             (lw (nl-canvas--canvas-width layer))
             (lh (nl-canvas--canvas-height layer))
             (clears (if (memq mode nl-canvas--clearing-modes) 1 0))
             (x (aref bounds 0)) (y (aref bounds 1))
             (right (aref bounds 2)) (bottom (aref bounds 3))
             (code (lambda (f) (pcase f ('zero 0) ('one 1) ('other 2) (_ 3)))))
        (when (= clears 0)
          (setq x (max x lx) right (min right (+ lx lw))
                y (max y ly) bottom (min bottom (+ ly lh))))
        (let ((w (- right x)) (h (- bottom y)))
          (when (and (> w 0) (> h 0))
            (let ((d (nl-canvas-gpu--handle canvas layer))
                  (source (if (nl-canvas-gpu--state layer)
                              (nl-canvas-gpu--source layer canvas)
                            (nl-canvas-gpu--temp
                             (nl-canvas-gpu--upload
                              (nl-canvas--canvas-pixels layer)))))
                  (off nl-canvas-gpu--none))
              (when mask
                (let ((cover (make-string (* w h) 0))
                      (at 0))
                  (dotimes (j h)
                    (let ((i (+ (* (+ y j) width) x)))
                      (dotimes (k w)
                        (aset cover at (aref mask (+ i k)))
                        (setq at (1+ at)))))
                  (setq off (nl-canvas-gpu--append cover))))
              (nl-canvas-gpu--queue
               'cv-composite
               (list d source (if (= off nl-canvas-gpu--none) d :data))
               (list x y w h width off
                     (+ lx 1048576) (+ ly 1048576) lw lh
                     (funcall code (car factors)) (funcall code (cadr factors))
                     clears)
               (* w h))
              (nl-canvas-gpu--limit)))))
      t)))

(defun nl-canvas-gpu--blur (layer sigma)
  (cond
   ((<= sigma 0.03) t)
   ((< sigma 2.0) (nl-canvas-gpu--fallback 'small-blur))
   (t
    (let* ((w (nl-canvas--canvas-width layer))
           (h (nl-canvas--canvas-height layer))
           (n (* w h))
           (d (floor (+ (* sigma 1.8799712059732503) 0.5)))
           (r (/ d 2))
           (sizes (if (= (% d 2) 1)
                      (list (cons r r) (cons r r) (cons r r))
                    (list (cons r (1- r)) (cons (1- r) r) (cons r r))))
           (buffer (nl-canvas-gpu--handle layer))
           (from (nl-canvas-gpu--temp
                  (nl-canvas-gpu--guard (nelisp-gpu-server-alloc (* 4 n)))))
           (to (nl-canvas-gpu--temp
                (nl-canvas-gpu--guard (nelisp-gpu-server-alloc (* 4 n))))))
      (nl-canvas-gpu--queue 'cv-planes (list buffer from) (list n) n 256)
      (dolist (column '(0 1))
        (dolist (size sizes)
          (nl-canvas-gpu--queue
           'cv-box (list from to)
           (list (* 4 n) n w h column (car size) (cdr size)) (* 4 n) 256)
          (cl-rotatef from to)))
      (nl-canvas-gpu--queue 'cv-unplanes (list from buffer) (list n) n 256)
      (nl-canvas-gpu--limit)
      t))))

(defun nl-canvas-gpu--image-data (canvas sx sy width height)
  (let ((state (nl-canvas-gpu--state canvas)))
    (unless (eq (nl-canvas-gpu--state-where state) 'cpu)
      (let* ((image (nl-canvas-create-image-data width height))
             (data (nl-canvas-image-data-data image))
             (w (nl-canvas--canvas-width canvas))
             (y (max 0 (- sy)))
             (bottom (min height (- (nl-canvas--canvas-height canvas) sy)))
             (left (max 0 (- sx)))
             (right (min width (- w sx))))
        (when (and (< y bottom) (< left right))
          (let* ((first (+ sy y))
                 (bytes (nl-canvas-gpu--read state (* first w)
                                             (* (- bottom y) w))))
            (while (< y bottom)
              (let ((i (* 4 (+ (* (- (+ sy y) first) w) left sx)))
                    (o (* 4 (+ (* y width) left)))
                    (end (* 4 (+ (* y width) right))))
                (while (< o end)
                  (unless (= (aref bytes (+ i 3)) 0)
                    (aset data o (aref bytes (+ i 2)))
                    (aset data (+ o 1) (aref bytes (+ i 1)))
                    (aset data (+ o 2) (aref bytes i))
                    (aset data (+ o 3) (aref bytes (+ i 3))))
                  (setq i (+ i 4) o (+ o 4))))
              (setq y (1+ y)))))
        image))))

(defun nl-canvas-gpu--layer (_canvas width height)
  (let* ((layer (nl-canvas--layer width height))
         (state (nl-canvas-gpu--state-make :canvas layer :where 'gpu)))
    (nl-canvas-gpu--attach layer state)
    (nl-canvas-gpu--room (* 4 width height) nil)
    (setf (nl-canvas-gpu--state-handle state)
          (nl-canvas-gpu--guard (nelisp-gpu-server-alloc (* width height))))
    (push state nl-canvas-gpu--states)
    layer))

(defun nl-canvas-gpu--release (layer)
  (let ((state (nl-canvas-gpu--state layer)))
    (when state (nl-canvas-gpu--drop state))))

(defun nl-canvas-gpu--attach (canvas state)
  (setf (nl-canvas--canvas-backend canvas)
        (nl-canvas--backend-make
         :sync #'nl-canvas-gpu--sync
         :discard #'nl-canvas-gpu--discard
         :fill #'nl-canvas-gpu--fill
         :paint #'nl-canvas-gpu--paint
         :picture #'nl-canvas-gpu--picture
         :composite #'nl-canvas-gpu--composite
         :blur #'nl-canvas-gpu--blur
         :layer #'nl-canvas-gpu--layer
         :release #'nl-canvas-gpu--release
         :image-data #'nl-canvas-gpu--image-data
         :bytes #'nl-canvas-gpu--ready-bytes
         :over #'nl-canvas-gpu--over-bytes
         :data state)))

;;;; Public functions

(defconst nl-canvas-gpu--hot-functions
  '(nl-canvas-gpu--bytes nl-canvas-gpu--unbytes nl-canvas-gpu--cover
    nl-canvas-gpu--coverage-of nl-canvas-gpu--coverage-bytes nl-canvas-gpu--gpu-cover
    nl-canvas-gpu--edge-data nl-canvas-gpu--mask-bytes
    nl-canvas-gpu--queue nl-canvas-gpu--append nl-canvas-gpu--paint
    nl-canvas-gpu--fill nl-canvas-gpu--handle nl-canvas-gpu--image-data
    nl-canvas-gpu-flush nl-canvas-gpu--picture nl-canvas-gpu--composite))

(defun nl-canvas-gpu-compile ()
  "Byte compile the loops of this library and of nl-canvas."
  (nl-canvas-compile)
  (when (and (fboundp 'byte-compile) (require 'bytecomp nil t))
    (dolist (f nl-canvas-gpu--hot-functions)
      (unless (compiled-function-p (symbol-function f))
        (byte-compile f)))))

(defun nl-canvas-gpu--probe ()
  "Return nil when the GPU can be used, else why not."
  (condition-case err
      (progn
        (nl-canvas-gpu--register)
        (unless (and nelisp-gpu--server-proc
                     (process-live-p nelisp-gpu--server-proc))
          (nelisp-gpu-server-start))
        (setq nl-canvas-gpu--process nelisp-gpu--server-proc)
        (let ((h (nelisp-gpu-server-alloc 64)))
          (nelisp-gpu-server-batch
           (list (list 'res h 0))
           (list (list 'cv-fill '(0) (list 0 0 8 8 #x01020304 8) 1)))
          (unless (equal (substring (nelisp-gpu-server-read-file h 0 64) 0 4)
                         (unibyte-string 4 3 2 1))
            (error "the device returns wrong pixels"))
          (nelisp-gpu-server-free h))
        (setq nl-canvas-gpu--coverage-kernels
              (condition-case nil
                  (progn
                    (nelisp-gpu-server-ensure-kernel 'cv-crossings)
                    (nelisp-gpu-server-ensure-kernel 'cv-coverage)
                    t)
                (error nil)))
        nil)
    (error (ignore-errors (nelisp-gpu-server-stop))
           (error-message-string err))))

(defun nl-canvas-gpu-available-p ()
  "Return non-nil when canvases can be drawn on the GPU.
The first failure is reported with one message."
  (when (or (eq nl-canvas-gpu--usable 'unknown)
            (and nl-canvas-gpu--usable
                 (not (and nelisp-gpu--server-proc
                           (eq nl-canvas-gpu--process nelisp-gpu--server-proc)
                           (process-live-p nelisp-gpu--server-proc)))))
    (when (and (eq nl-canvas-gpu--usable t) nl-canvas-gpu--states)
      (nl-canvas-gpu--lose '(error "the server has gone")))
    (let ((why (nl-canvas-gpu--probe)))
      (setq nl-canvas-gpu--usable (not why))
      (when why
        (message "nl-canvas-gpu: using the CPU: %s" why))))
  nl-canvas-gpu--usable)

(defun nl-canvas-gpu-create (width height &rest options)
  "Return a WIDTH by HEIGHT canvas drawing on the GPU.
OPTIONS are :background COLOR.  Without a usable GPU the canvas is an
ordinary one."
  (let ((canvas (nl-canvas-create width height (plist-get options :background))))
    (when (and (<= (* width height) (* 2048 2048))
               (nl-canvas-gpu-available-p))
      (nl-canvas-gpu--attach
       canvas (nl-canvas-gpu--state-make :canvas canvas :where 'cpu))
      ;; A uniform canvas needs no upload.
      (nl-canvas-gpu--upload-uniform canvas))
    canvas))

(defun nl-canvas-gpu-attach (canvas)
  "Let the GPU draw CANVAS, an ordinary one, keeping its picture.
Return non-nil when it now does."
  (or (nl-canvas-gpu-p canvas)
      (when (and (<= (nl-canvas-gpu--size canvas) (* 2048 2048))
                 (nl-canvas-gpu-available-p))
        (nl-canvas-gpu--attach
         canvas (nl-canvas-gpu--state-make :canvas canvas :where 'cpu))
        t)))

(defun nl-canvas-gpu-discard (canvas)
  "Forget the GPU copy of CANVAS, whose picture is not wanted any more."
  (let ((state (nl-canvas-gpu--state canvas)))
    (when state
      (nl-canvas-gpu--drop state)
      (setf (nl-canvas--canvas-backend canvas) nil))))

(defun nl-canvas-gpu-note-read (canvas)
  "Count a read of CANVAS by the CPU and return the number of them.
The count is 0 for a canvas which is not on the GPU."
  (let ((state (nl-canvas-gpu--state canvas)))
    (if state (cl-incf (nl-canvas-gpu--state-reads state)) 0)))

(defun nl-canvas-gpu-reads (canvas)
  "The number of reads of CANVAS by the CPU, see `nl-canvas-gpu-note-read'."
  (let ((state (nl-canvas-gpu--state canvas)))
    (if state (nl-canvas-gpu--state-reads state) 0)))

(defun nl-canvas-gpu--upload-uniform (canvas)
  (let ((state (nl-canvas-gpu--state canvas))
        (color (aref (nl-canvas--canvas-pixels canvas) 0))
        (width (nl-canvas--canvas-width canvas))
        (height (nl-canvas--canvas-height canvas)))
    (nl-canvas-gpu--room (* 4 width height) nil)
    (setf (nl-canvas-gpu--state-handle state)
          (nl-canvas-gpu--guard (nelisp-gpu-server-alloc (* width height))))
    (push state nl-canvas-gpu--states)
    (nl-canvas-gpu--touch state)
    (setf (nl-canvas-gpu--state-where state) 'gpu)
    (unless (= color 0)
      (nl-canvas-gpu--fill canvas (vector 0 0 width height) color))))

(defun nl-canvas-gpu-p (canvas)
  "Return non-nil when CANVAS draws on the GPU."
  (and (nl-canvas-gpu--state canvas) t))

(defun nl-canvas-gpu-release (canvas)
  "Move CANVAS off the GPU; it stays usable as an ordinary canvas."
  (let ((state (nl-canvas-gpu--state canvas)))
    (when state
      (nl-canvas-gpu--sync canvas nil)
      (nl-canvas-gpu--drop state)
      (setf (nl-canvas--canvas-backend canvas) nil)
      (nl-canvas-gpu-flush))))

(defun nl-canvas-gpu--ready-bytes (canvas)
  "(BYTES . OPAQUE) of CANVAS when its picture is on the GPU, else nil.
BYTES are as `nl-canvas-gpu-pixels' returns them; the server says OPAQUE."
  (let ((state (nl-canvas-gpu--state canvas)))
    (and state (not (eq (nl-canvas-gpu--state-where state) 'cpu))
         (progn
           (nl-canvas-gpu-flush)
           (nl-canvas-gpu--guard
            (nelisp-gpu-server-read-frame
             (nl-canvas-gpu--state-handle state) 0 (nl-canvas-gpu--size canvas)
             (nl-canvas--canvas-width canvas)))))))

(defun nl-canvas-gpu--over-bytes (canvas background)
  "The picture of CANVAS over BACKGROUND, #xRRGGBB, as opaque B G R A bytes.
Return nil when the picture is not on the GPU."
  (let ((state (nl-canvas-gpu--state canvas)))
    (when (and state (not (eq (nl-canvas-gpu--state-where state) 'cpu)))
      (let ((size (nl-canvas-gpu--size canvas)))
        (unless (nl-canvas-gpu--state-shown state)
          (nl-canvas-gpu--room (* 4 size) (list state))
          (setf (nl-canvas-gpu--state-shown state)
                (nl-canvas-gpu--guard (nelisp-gpu-server-alloc size))))
        (nl-canvas-gpu--queue 'cv-show
                              (list (nl-canvas-gpu--state-handle state)
                                    (nl-canvas-gpu--state-shown state))
                              (list size background) size)
        ;; Showing is no drawing.
        (setq nl-canvas-gpu--draws (1- nl-canvas-gpu--draws))
        (nl-canvas-gpu-flush)
        (car (nl-canvas-gpu--guard
              (nelisp-gpu-server-read-frame
               (nl-canvas-gpu--state-shown state) 0 size
               (nl-canvas--canvas-width canvas))))))))

(defun nl-canvas-gpu-pixels (canvas)
  "Return the pixels of CANVAS as a unibyte string of unmultiplied ARGB32.
The bytes of each pixel are B G R A, as `nl-canvas-image-data-type' `string'
takes them.  CANVAS may also be an ordinary canvas."
  (let ((state (nl-canvas-gpu--state canvas)))
    (if (and state (not (eq (nl-canvas-gpu--state-where state) 'cpu)))
        (nl-canvas-gpu--read state 0 (nl-canvas-gpu--size canvas))
      (nl-canvas-gpu--bytes (nl-canvas--canvas-pixels canvas)))))

(provide 'nl-canvas-gpu)
;;; nl-canvas-gpu.el ends here
