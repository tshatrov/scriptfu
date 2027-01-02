;;; Extract background/foreground from animation
;;; v. 0.4 - GIMP 3 Script-Fu v3 port + cycle layer functionality


(define (bgmask-selection-exists? img)
  (not (gimp-selection-is-empty img)))

;; GIMP 3 does not expose progress updates to Script-Fu v3.
(define (bgmask-progress-update percentage)
  (gimp-progress-pulse))

(define (bgmask-object-present? obj)
  (and obj (not (and (number? obj) (< obj 0))) #t))

(define (bgmask-layer-mask layer)
  (let ((mask (gimp-layer-get-mask layer)))
    (and (bgmask-object-present? mask) mask)))

(define (bgmask-layer-in-list? layer lst)
  (cond ((null? lst) #f)
        ((equal? layer (car lst)) #t)
        (else (bgmask-layer-in-list? layer (cdr lst)))))

(define (bgmask-layer-selected? img layer)
  (bgmask-layer-in-list? layer (vector->list (gimp-image-get-selected-layers img))))

(define (bgmask-no-floating-selection? img)
  (not (bgmask-object-present? (gimp-image-get-floating-sel img))))

;; GIMP 3 adapters for drawing operations removed from the PDB.
(define (bgmask-merge-filter drawable name . properties)
  (apply gimp-drawable-merge-new-filter
         drawable name 0 LAYER-MODE-REPLACE 1.0 properties))

(define (bgmask-desaturate layer)
  ;; The legacy gimp-desaturate procedure uses Lightness (HSL).
  (bgmask-merge-filter layer "gimp:desaturate" "mode" DESATURATE-LIGHTNESS))

(define (bgmask-threshold layer low high)
  (bgmask-merge-filter layer "gimp:threshold"
                       "channel" HISTOGRAM-VALUE
                       "low" (/ low 255.0) "high" (/ high 255.0)))

(define (bgmask-levels layer low high)
  ;; The legacy Levels operation works on gamma-encoded (non-linear) values.
  (bgmask-merge-filter layer "gimp:levels"
                       "channel" HISTOGRAM-VALUE
                       "low-input" (/ low 255.0) "high-input" (/ high 255.0)
                       "clamp-input" #f "gamma" 1.0
                       "low-output" 0.0 "high-output" 1.0 "clamp-output" #f
                       "trc" 1))

(define (bgmask-gaussian-blur layer rx ry)
  (bgmask-merge-filter layer "gegl:gaussian-blur"
                       "std-dev-x" rx "std-dev-y" ry "filter" "auto"))

(define (bgmask-convolution-matrix layer)
  (bgmask-merge-filter layer "gegl:convolution-matrix"
                       "a1" 1.0 "a2" 1.0 "a3" 1.0 "a4" 1.0 "a5" 1.0
                       "b1" 1.0 "b2" 1.0 "b3" 1.0 "b4" 1.0 "b5" 1.0
                       "c1" 1.0 "c2" 1.0 "c3" 0.0 "c4" 1.0 "c5" 1.0
                       "d1" 1.0 "d2" 1.0 "d3" 1.0 "d4" 1.0 "d5" 1.0
                       "e1" 1.0 "e2" 1.0 "e3" 1.0 "e4" 1.0 "e5" 1.0
                       "divisor" 25.0 "offset" 0.0
                       "red" #t "green" #t "blue" #t "alpha" #f
                       "normalize" #f))

(define (bgmask-selection-to-path img drw)
  (plug-in-sel2path #:run-mode RUN-NONINTERACTIVE
                    #:image img
                    #:drawables (vector drw))
  (let ((paths (gimp-image-get-selected-paths img)))
    (and (> (vector-length paths) 0) (vector-ref paths 0))))

(define (bgmask-diff-layers img layer1 layer2 threshold buffer)
  (let* ((layer1-copy (gimp-layer-copy layer1))
         (layer2-copy (gimp-layer-copy layer2)))
    (gimp-image-insert-layer img layer1-copy 0 0)
    (gimp-image-insert-layer img layer2-copy 0 0)
    (gimp-layer-set-mode layer2-copy LAYER-MODE-DIFFERENCE-LEGACY)
    (gimp-item-set-visible layer2-copy #t)
    (let ((layer (gimp-image-merge-down img layer2-copy CLIP-TO-BOTTOM-LAYER)))
      (cond ((> buffer 0)
             (bgmask-desaturate layer)
             (bgmask-levels layer threshold (min (+ threshold buffer) 255)))
            (else
             (bgmask-desaturate layer)
             (bgmask-threshold layer threshold 255)))
      layer)))

(define (bgmask-remove-alpha-channel layer)
  (let ((mask (gimp-layer-create-mask layer ADD-MASK-ALPHA-TRANSFER)))
    (gimp-layer-add-mask layer mask)
    (gimp-layer-remove-mask layer MASK-DISCARD)))

;; Averaging color values with opacity, the reference guide:
;; Ln - opacity 100/n
;; ...
;; L3 - opacity 100/3
;; L2 - opacity 100/2
;; L1 - opacity 100/1

(define (bgmask-average-layers img lst get-layer no-alpha)
  (let ((i 1)
        (res #f))
    (for-each
     (lambda (x)
       (let* ((layer (get-layer x))
              (opacity (gimp-layer-get-opacity layer)))
         (cond ((> i 1)
                (gimp-layer-set-opacity layer (/ opacity i))
                (gimp-item-set-visible layer #t)
                (set! res (gimp-image-merge-down img layer CLIP-TO-BOTTOM-LAYER)))
               (else (set! res layer)))
         (set! i (+ i 1))))
     lst)
    (if (and res no-alpha) (bgmask-remove-alpha-channel res))
    res))

(define (bgmask-diff-matrix img layer other-layers threshold)
  (bgmask-average-layers img other-layers
                         (lambda (other-layer)
                           (bgmask-diff-layers img layer other-layer threshold 0))
                         #f))

(define (bgmask-produce-premasks img prime-matrix matrices)
  (map
   (lambda (matrix)
     (let ((prime-copy (gimp-layer-copy prime-matrix))
           (pos (gimp-image-get-item-position img matrix)))
       (gimp-image-insert-layer img prime-copy 0 pos)
       (gimp-layer-set-mode prime-copy LAYER-MODE-DIFFERENCE-LEGACY)
       (gimp-item-set-visible prime-copy #t)
       (let ((merged (gimp-image-merge-down img prime-copy CLIP-TO-BOTTOM-LAYER)))
         (bgmask-threshold merged 1 255)
         merged)))
   matrices))

(define (bgmask-mask-common img mask-layer)
  "Make a selection from a layer that's supposed to be a mask but isn't"
  (let ((mask (gimp-layer-create-mask mask-layer ADD-MASK-COPY)))
    (gimp-layer-add-mask mask-layer mask)
    (gimp-image-select-item img CHANNEL-OP-REPLACE mask)
    (gimp-layer-remove-mask mask-layer MASK-DISCARD)))

(define (bgmask-create-layer-with-mask img source-layer mask-layer)
  (let ((layer (gimp-layer-copy source-layer)))
    ;; The legacy copy's TRUE argument requested an alpha channel.
    (gimp-layer-add-alpha layer)
    (gimp-image-insert-layer img layer 0 0)
    (bgmask-mask-common img mask-layer)
    (if (bgmask-selection-exists? img)
        (gimp-drawable-edit-clear layer))
    (gimp-selection-none img)
    (gimp-image-remove-layer img mask-layer)
    layer))

(define (bgmask-diff-median img layers threshold)
  (for-each (lambda (layer) (gimp-item-set-visible layer #t)) layers)
  (let* ((nl (length layers)) (i 0)
         (matrices (map (lambda (layer)
                          (bgmask-progress-update (/ i nl)) (set! i (+ i 1))
                          (bgmask-diff-matrix img layer layers threshold))
                        layers))
         (prime-matrix #f))
    (for-each
     (lambda (matrix)
       (let ((matrix-copy (gimp-layer-copy matrix)))
         (gimp-image-insert-layer img matrix-copy 0 0)
         (if prime-matrix
             (begin
               (gimp-layer-set-mode matrix-copy LAYER-MODE-DARKEN-ONLY-LEGACY)
               (gimp-item-set-visible matrix-copy #t)
               (set! prime-matrix (gimp-image-merge-down img matrix-copy CLIP-TO-BOTTOM-LAYER)))
             (set! prime-matrix matrix-copy))))
     matrices)
    (set! matrices (bgmask-produce-premasks img prime-matrix matrices))
    (gimp-image-remove-layer img prime-matrix)
    (bgmask-progress-update 1)
    (let* ((components (let loop ((li layers)
                                  (mi matrices))
                         (cond ((null? li) '())
                               (else (cons (bgmask-create-layer-with-mask img (car li) (car mi))
                                           (loop (cdr li) (cdr mi)))))))
           (background (bgmask-average-layers img components (lambda (x) x) #t)))
      (gimp-item-set-name background "Background [bg]")
      (gimp-image-reorder-item img background 0 (vector-length (gimp-image-get-layers img)))
      background)))

(define (bgmask-get-layers img)
  (reverse (vector->list (gimp-image-get-layers img))))

(define (bgmask-image-copy img)
  (let ((newimg (gimp-image-new
                      (gimp-image-get-width img)
                      (gimp-image-get-height img)
                      RGB))
        (layers (bgmask-get-layers img)))
    (for-each
     (lambda (layer)
       (let ((layer-copy (gimp-layer-new-from-drawable layer newimg)))
         (gimp-image-insert-layer newimg layer-copy 0 0)))
     layers)
    newimg))

(define (bgmask-display-image img)
  ;; There is no display in a headless GIMP process.
  (catch #f
    (gimp-display-new img)
    (gimp-displays-flush)
    #t))

(define (bgmask-all-layers img threshold)
  (let ((newimg (bgmask-image-copy img)))
    (gimp-image-undo-disable newimg)
    (bgmask-diff-median newimg (bgmask-get-layers newimg) threshold)
    (gimp-image-undo-enable newimg)
    (bgmask-display-image newimg)
    newimg))

(define (script-fu-bgmask-all-layers img threshold)
  (script-fu-use-v3)
  (bgmask-all-layers img threshold))

(script-fu-register-procedure
 "script-fu-bgmask-all-layers"
 "Extract background..."
 "Extract background from animation frames"
 "Timofei Shatrov"
 "October 27, 2012"
 SF-IMAGE     "Image to use"       -1
 SF-ADJUSTMENT "Threshold" '(10 1 255 1 5 0 SF-SPINNER)
 )

(script-fu-menu-register "script-fu-bgmask-all-layers" "<Image>/Script-Fu/BgMask")

(define (bgmask-mask-against-background img bg layers threshold buffer)
  (gimp-image-undo-group-start img)
  (gimp-item-set-visible bg #t)
  (let ((nl (length layers)) (i 0))
    (for-each
     (lambda (layer)
       (bgmask-progress-update (/ i nl)) (set! i (+ i 1))
       (let ((diff (bgmask-diff-layers img bg layer threshold buffer)))
         (bgmask-mask-common img diff)
         (let ((mask (gimp-layer-create-mask layer ADD-MASK-SELECTION)))
           (gimp-layer-add-mask layer mask))
         (gimp-selection-none img)
         (gimp-image-remove-layer img diff)))
     layers))
  (gimp-image-undo-group-end img)
  (gimp-displays-flush))

(define (script-fu-mask-against-background img threshold buffer)
  (script-fu-use-v3)
  (let* ((layers (bgmask-get-layers img)))
    (unless (null? layers)
      (bgmask-mask-against-background img (car layers) (cdr layers) threshold buffer))))

(script-fu-register-procedure
 "script-fu-mask-against-background"
 "Mask against background..."
 "Create difference masks for all layers compared to bottom layer"
 "Timofei Shatrov"
 "October 27, 2012"
 SF-IMAGE     "Image to use"       -1
 SF-ADJUSTMENT "Threshold" '(10 1 255 1 5 0 SF-SPINNER)
 SF-ADJUSTMENT "Buffer" '(0 0 50 1 5 0 SF-SPINNER)
 )

(script-fu-menu-register  "script-fu-mask-against-background" "<Image>/Script-Fu/BgMask")

(define (bgmask-vector-for-each fn vec)
  "Run fn on each element of vec"
  (do ((len (vector-length vec))
       (i 0 (+ i 1)))
      ((= i len))
    (fn (vector-ref vec i))))

(define (bgmask-walk-layers-recursive img test fn)
  (let loop ((layers (gimp-image-get-layers img)))
    (bgmask-vector-for-each
     (lambda (layer)
       (cond ((test layer) (fn layer))
             ((gimp-item-is-group layer)
              (loop (gimp-item-get-children layer)))))
     layers)))

(define (script-fu-average-linked-layers img delete-originals no-alpha)
  (script-fu-use-v3)
  (gimp-image-undo-group-start img)
  (let* ((selected (vector->list (gimp-image-get-selected-layers img)))
         (layers '()) (originals '()))
    (bgmask-walk-layers-recursive
     img (lambda (layer) (bgmask-layer-in-list? layer selected))
     (lambda (layer)
       (let ((layer-copy (gimp-layer-copy layer)))
         (gimp-image-insert-layer img layer-copy 0 0)
         (gimp-item-set-visible layer-copy #t)
         (set! originals (cons layer originals))
         (set! layers (cons layer-copy layers)))))
    (unless (null? layers)
      (let ((res (bgmask-average-layers img (reverse layers) (lambda (x) x) (= no-alpha TRUE))))
        (gimp-item-set-name res "Average")
        (if (= delete-originals TRUE)
            (for-each (lambda (layer) (gimp-image-remove-layer img layer)) originals)))))
  (gimp-image-undo-group-end img)
  (gimp-displays-flush))

(script-fu-register-procedure
 "script-fu-average-linked-layers"
 "Average selected layers..."
 "Create a layer from selected layers with averaged pixel values"
 "Timofei Shatrov"
 "October 28, 2012"
 SF-IMAGE     "Image to use"       -1
 SF-TOGGLE "Delete originals" FALSE
 SF-TOGGLE "Remove alpha from result" FALSE
 )

(script-fu-menu-register  "script-fu-average-linked-layers" "<Image>/Script-Fu/BgMask")

;; Manually extract background

(define (bgmask-make-image-sized-layer img name)
  (gimp-layer-new img name
                  (gimp-image-get-width img)
                  (gimp-image-get-height img)
                  RGBA-IMAGE 100 LAYER-MODE-NORMAL-LEGACY))

(define *bgmask-manual-bg-group-name* "BgMask: select background")
(define *bgmask-manual-bg-layer-name* "BgMask: Background buffer")
(define *bgmask-manual-alpha-layer-name* "BgMask: Background alpha")

(define (bgmask-manual-bg-init img)
  (let ((group (gimp-group-layer-new img *bgmask-manual-bg-group-name*))
        (bg-layer (bgmask-make-image-sized-layer img *bgmask-manual-bg-layer-name*))
        (alpha-layer (bgmask-make-image-sized-layer img *bgmask-manual-alpha-layer-name*)))
    (gimp-drawable-fill alpha-layer FILL-BACKGROUND)
    (gimp-image-insert-layer img group 0 0)
    (gimp-image-insert-layer img bg-layer group 0)
    (gimp-image-insert-layer img alpha-layer group 0)
    (let ((mask (gimp-layer-create-mask alpha-layer ADD-MASK-BLACK)))
      (gimp-layer-add-mask alpha-layer mask))))

(define (bgmask-manual-bg-check-consistency img group)
  "Check consistency of bgmask's layer group"
  (let ((n-children (gimp-item-get-children group))
        (raise-error (lambda () (error "BgMask's layer group is corrupt. Please fix or remove it"))))
    (if (< (vector-length n-children) 2) (raise-error)
        (let ((first-layer (vector-ref n-children 0))
              (second-layer (vector-ref n-children 1)))
          (cond ((not (bgmask-layer-mask first-layer)) (raise-error))
                ((not (gimp-drawable-has-alpha second-layer)) (raise-error))
                (#t #t))))))

(define (bgmask-manual-bg-check img)
  "Check whether bgmask's layer group exists"
  (let ((n-layers (gimp-image-get-layers img)))
    (unless (= (vector-length n-layers) 0)
      (let ((first-layer (vector-ref n-layers 0)))
        (and (gimp-item-is-group first-layer)
             (string=? (gimp-item-get-name first-layer)
                       *bgmask-manual-bg-group-name*)
             (bgmask-manual-bg-check-consistency img first-layer))))))

(define (bgmask-manual-update-alpha img)
  (let* ((group (vector-ref (gimp-image-get-layers img) 0))
         (group-layers (gimp-item-get-children group))
         (alpha-layer (vector-ref group-layers 0))
         (bg-layer (vector-ref group-layers 1)))
    (gimp-image-select-item img CHANNEL-OP-REPLACE bg-layer)
    (if (bgmask-layer-mask alpha-layer)
        (gimp-layer-remove-mask alpha-layer MASK-DISCARD))
    (let ((mask (gimp-layer-create-mask alpha-layer ADD-MASK-SELECTION)))
      (gimp-layer-add-mask alpha-layer mask))
    (gimp-selection-none img)
    (gimp-item-set-visible alpha-layer #t)
    (gimp-item-set-visible group #t)))

(define (bgmask-manual-add-selection img drw)
  (and (bgmask-no-floating-selection? img)
       (let* ((group (vector-ref (gimp-image-get-layers img) 0))
              (bg-layer (vector-ref (gimp-item-get-children group) 1)))
         (if (not (equal? bg-layer drw))
             (let* ((pasted (begin
                              (gimp-edit-copy (vector drw))
                              (gimp-edit-paste drw #t)))
                    (floating (and (> (vector-length pasted) 0)
                                   (vector-ref pasted (- (vector-length pasted) 1)))))
               (if floating
                   (begin
                     (gimp-floating-sel-to-layer floating)
                     (gimp-image-reorder-item img floating group 2)
                     (gimp-item-set-visible floating #t)
                     (gimp-item-set-visible bg-layer #t)
                     (let ((new-bg (gimp-image-merge-down img bg-layer CLIP-TO-IMAGE)))
                       (gimp-item-set-name new-bg *bgmask-manual-bg-layer-name*)))))))))

(define (bgmask-find-visible-frame img drw)
  "If none are visible, use drw"
  (let loop ((layers (cdr (vector->list (gimp-image-get-layers img)))))
    (cond ((null? layers) drw)
          ((gimp-item-get-visible (car layers)) (car layers))
          (#t (loop (cdr layers))))))

(define (script-fu-bgmask-manual-bg img drawables)
  (script-fu-use-v3)
  (if (> (vector-length drawables) 0)
      (let ((drw (vector-ref drawables 0)))
        (gimp-image-undo-group-start img)
        (if (not (bgmask-manual-bg-check img)) (bgmask-manual-bg-init img))
        ;; If there is a selection, add it to the background.
        (if (bgmask-selection-exists? img)
            ;; Select the first visible frame, so the user gets what they see.
            (begin
              (set! drw (bgmask-find-visible-frame img drw))
              (bgmask-manual-add-selection img drw)))
        (bgmask-manual-update-alpha img)
        (gimp-image-set-selected-layers img (vector drw))
        (gimp-image-undo-group-end img)
        (gimp-displays-flush))))

(script-fu-register-filter
 "script-fu-bgmask-manual-bg"
 "Extract background manually"
 "Adds current selection to a background buffer layer. There's another layer above it that serves as visual aid to easily see the parts that were already selected. Bind this function to a key."
 "Timofei Shatrov"
 "Copyright 2012"
 "December 15, 2012"
 "RGB RGBA GRAY GRAYA"
 SF-ONE-OR-MORE-DRAWABLE
 )

(script-fu-menu-register  "script-fu-bgmask-manual-bg" "<Image>/Script-Fu/BgMask")

;; Mask adjustments

(define (bgmask-apply-masks img)
  (bgmask-vector-for-each
   (lambda (layer)
     (if (bgmask-layer-mask layer)
         (gimp-layer-remove-mask layer MASK-APPLY)))
   (gimp-image-get-layers img)))

(define (bgmask-adjust-mask-blur img drw amount)
  (let ((mask (bgmask-layer-mask drw)))
    (if (and mask (> amount 0))
        (bgmask-gaussian-blur mask amount amount))))

(define (bgmask-adjust-mask-grow img drw amount)
  "Shrink if amount < 0"
  (let ((mask (bgmask-layer-mask drw)))
    (cond ((not mask))
          ((= amount 0))
          (#t
           (gimp-image-select-item img CHANNEL-OP-REPLACE mask)
           (if (> amount 0)
               (gimp-selection-grow img amount)
               (gimp-selection-shrink img (- amount)))
           (gimp-layer-remove-mask drw MASK-DISCARD)
           (let ((newmask (gimp-layer-create-mask drw ADD-MASK-SELECTION)))
             (gimp-layer-add-mask drw newmask))
           (gimp-selection-none img)))))

(define (bgmask-transfer-alpha img)
  (bgmask-vector-for-each
   (lambda (layer)
     (cond
      ((bgmask-layer-mask layer))
      ((begin
         (gimp-selection-all img)
         (gimp-image-select-item img CHANNEL-OP-SUBTRACT layer)
         (not (bgmask-selection-exists? img))))
      (#t (gimp-selection-none img)
          (let ((newmask (gimp-layer-create-mask layer ADD-MASK-ALPHA-TRANSFER)))
            (gimp-layer-add-mask layer newmask)))))
   (gimp-image-get-layers img)))

(define (bgmask-adjust-mask-denoise img drw amount)
  (let ((mask (bgmask-layer-mask drw)))
    (cond ((not mask))
          ((= amount 0))
          (#t
           (gimp-image-select-item img CHANNEL-OP-REPLACE mask)
           (gimp-selection-invert img)
           (let ((temp1 (bgmask-make-image-sized-layer img "Bgmask denoise: temp")))
             (gimp-drawable-fill temp1 FILL-WHITE)
             (gimp-image-insert-layer img temp1 0 0)
             (gimp-context-push)
             (gimp-context-set-foreground '(0 0 0))
             (if (bgmask-selection-exists? img)
                 (gimp-drawable-edit-fill temp1 FILL-FOREGROUND))
             (gimp-selection-none img)
             (bgmask-convolution-matrix temp1)
             (gimp-context-set-sample-threshold-int (* 12 amount))

             (gimp-image-select-color img CHANNEL-OP-REPLACE temp1 '(0 0 0))
             (gimp-context-set-foreground '(0 0 0))
             (gimp-drawable-edit-fill mask FILL-FOREGROUND)

             (gimp-image-select-color img CHANNEL-OP-REPLACE temp1 '(255 255 255))
             (gimp-context-set-foreground '(255 255 255))
             (gimp-drawable-edit-fill mask FILL-FOREGROUND)
             (gimp-image-remove-layer img temp1))
             (gimp-context-pop)
             (gimp-selection-none img)))))

(define (bgmask-adjust-mask-smoothen img drw amount)
  (let ((mask (bgmask-layer-mask drw))
        (threshold amount))
    (cond ((not mask))
          (#t
           (if (> amount 0) (bgmask-threshold mask threshold 255))
           (gimp-image-select-item img CHANNEL-OP-REPLACE mask)
           (let ((path (bgmask-selection-to-path img drw)))
             (gimp-selection-none img)
             (if path
                 (begin
                   (gimp-context-push)
                   (gimp-context-set-foreground '(0 0 0))
                   (gimp-drawable-edit-fill mask FILL-FOREGROUND)
                   (gimp-image-select-item img CHANNEL-OP-REPLACE path)
                   (if (bgmask-selection-exists? img)
                       (gimp-drawable-edit-fill mask FILL-WHITE))
                   (gimp-context-pop)
                   (gimp-image-remove-path img path))))
           (gimp-selection-none img)))))

(define (script-fu-bgmask-adjust-masks img transfer-alpha denoise blur grow smoothen apply-masks)
  (script-fu-use-v3)
  (gimp-image-undo-group-start img)
  (if (= transfer-alpha TRUE) (bgmask-transfer-alpha img))
  (let ((nl (vector-length (gimp-image-get-layers img))) (i 0))
    (bgmask-vector-for-each
     (lambda (layer)
       (bgmask-progress-update (/ i nl)) (set! i (+ i 1))
       (bgmask-adjust-mask-denoise img layer denoise)
       (bgmask-adjust-mask-blur img layer blur)
       (bgmask-adjust-mask-grow img layer grow)
       (if (= smoothen TRUE) (bgmask-adjust-mask-smoothen img layer 128)))
     (gimp-image-get-layers img)))
  (if (= apply-masks TRUE) (bgmask-apply-masks img))
  (gimp-image-undo-group-end img)
  (gimp-displays-flush))

(script-fu-register-procedure
 "script-fu-bgmask-adjust-masks"
 "Mask adjustments..."
 "Grow/shrink/blur all masks in the image and/or mass apply them"
 "Timofei Shatrov"
 "May 21, 2013"
 SF-IMAGE      "Image to use"       -1
 SF-TOGGLE     "1. Transfer alpha channel to masks" FALSE
 SF-ADJUSTMENT "2. Denoise amount (0-10)" '(0 0 10 1 5 0 SF-SPINNER)
 SF-ADJUSTMENT "3. Blur radius" '(0 0 255 1 5 1 SF-SPINNER)
 SF-ADJUSTMENT "4. Grow/shrink amount" '(0 -255 255 1 5 0 SF-SPINNER)
 SF-TOGGLE     "5. Smoothen via paths" FALSE
 SF-TOGGLE     "6. Apply masks" FALSE
 )

(script-fu-menu-register "script-fu-bgmask-adjust-masks" "<Image>/Script-Fu/BgMask")


(define (bgmask-calculate-covering-path img radius)
  (let* ((width (gimp-image-get-width img))
         (height (gimp-image-get-height img))
         (path '()))
    (let loop ((x 0) (y 0) (dir -1))
      (cond ((> x width) (map exact->inexact path))
            (else (set! path (append path (list x y)))
                  (cond ((= dir -1) (loop x height 0))
                        ((= dir 1) (loop x 0 0))
                        ((= dir 0) (loop (+ x radius) y (if (= y 0) -1 1)))))))))

(define (bgmask-clone-color-erase img source target)
  (gimp-context-push)
  (let* ((radius 100)
         (path (bgmask-calculate-covering-path img radius))
         (brush (gimp-brush-new "BgMask temp brush")))
    (gimp-brush-set-shape brush BRUSH-GENERATED-CIRCLE)
    (gimp-brush-set-hardness brush 1)
    (gimp-brush-set-radius brush radius)
    (gimp-context-set-brush brush)
    (gimp-context-set-sample-merged #f)
    (gimp-context-set-paint-mode LAYER-MODE-COLOR-ERASE-LEGACY)
    (gimp-context-set-opacity 100)
    (gimp-context-set-brush-aspect-ratio 0)
    (gimp-context-set-brush-angle 0)
    (gimp-context-set-brush-size radius)
    (gimp-clone target source CLONE-IMAGE 0 0 (list->vector path))
    (gimp-resource-delete brush))
  (gimp-context-pop))

(define (script-fu-bgmask-blend-edges img amount)
  (script-fu-use-v3)
  (gimp-image-undo-group-start img)
  (let* ((layers (bgmask-get-layers img))
         (bg (car layers))
         (rest (cdr layers))
         (nl (length rest)) (i 0))
    (for-each
     (lambda (layer)
       (bgmask-progress-update (/ i nl)) (set! i (+ i 1))
       (if (bgmask-layer-mask layer)
           (gimp-layer-remove-mask layer MASK-APPLY))
       (gimp-image-select-item img CHANNEL-OP-REPLACE layer)
       (gimp-selection-invert img)
       (if (bgmask-selection-exists? img)
           (begin
             (gimp-selection-grow img amount)
             (bgmask-clone-color-erase img bg layer))))
     layers))
  (gimp-selection-none img)
  (gimp-image-undo-group-end img)
  (gimp-displays-flush))

(script-fu-register-procedure
 "script-fu-bgmask-blend-edges"
 "Blend edges..."
 "Blend edges using Color to Alpha algorithm using background as a reference"
 "Timofei Shatrov"
 "May 19, 2013"
 SF-IMAGE     "Image to use"       -1
 SF-ADJUSTMENT "Radius" '(1 0 255 1 5 0 SF-SPINNER)
 )

(script-fu-menu-register "script-fu-bgmask-blend-edges" "<Image>/Script-Fu/BgMask")

;; Ported from cycle-layer-visibility_0.scm (version 0.2)
;; Original authors: Edward Hutchins & Randall Sawyer.

(define (bgmask-cycle-layers img)
  (let* ((all-layers (gimp-image-get-layers img))
         (count (vector-length all-layers))
         (skip-top-group
          (and (> count 0)
               (let ((top-layer (vector-ref all-layers 0)))
                 (and (gimp-item-is-group top-layer)
                      (string=? (gimp-item-get-name top-layer)
                                *bgmask-manual-bg-group-name*))))))
    (if (not skip-top-group)
        all-layers
        (let ((layers (make-vector (- count 1)))
              (j 0))
          (do ((i 1 (+ i 1)))
              ((= i count))
            (vector-set! layers j (vector-ref all-layers i))
            (set! j (+ j 1)))
          layers))))

(define (bgmask-cycle-layer-position layers current-layer)
  (let loop ((i 0))
    (cond ((= i (vector-length layers)) -1)
          ((equal? current-layer (vector-ref layers i)) i)
          (else (loop (+ i 1))))))

(define (bgmask-cycle-current-layer drawable)
  (if (gimp-item-id-is-layer-mask drawable)
      (gimp-layer-from-mask drawable)
      drawable))

(define (bgmask-cycle-layer-visibility img current-drawable select-layer)
  (let* ((current-layer (bgmask-cycle-current-layer current-drawable))
         (layers (bgmask-cycle-layers img))
         (num-layers (vector-length layers))
         (layer-pos (bgmask-cycle-layer-position layers current-layer)))
    (if (and (> num-layers 0) (>= layer-pos 0))
        (let* ((new-layer-pos (select-layer layer-pos))
               (target-layer #f)
               (i (- num-layers 1)))
          (if (< new-layer-pos 0) (set! new-layer-pos i))
          (if (> new-layer-pos i) (set! new-layer-pos 0))
          (set! target-layer (vector-ref layers new-layer-pos))
          (gimp-image-undo-group-start img)
          (if (gimp-item-id-is-layer-mask current-drawable)
              (gimp-layer-set-edit-mask current-layer #f))
          (if (bgmask-layer-mask target-layer)
              (gimp-layer-set-edit-mask target-layer #f))
          (gimp-image-set-selected-layers img (vector target-layer))
          (while (>= i 0)
            (let ((layer (vector-ref layers i)))
              (gimp-item-set-visible layer (if (= i new-layer-pos) #t #f))
              (set! i (- i 1))))
          (gimp-image-undo-group-end img)
          (gimp-displays-flush)))))

(define (cycle-layer-visibility-prev img drawables)
  (script-fu-use-v3)
  (if (> (vector-length drawables) 0)
      (bgmask-cycle-layer-visibility img (vector-ref drawables 0)
                                     (lambda (pos) (- pos 1)))))

(define (cycle-layer-visibility-next img drawables)
  (script-fu-use-v3)
  (if (> (vector-length drawables) 0)
      (bgmask-cycle-layer-visibility img (vector-ref drawables 0)
                                     (lambda (pos) (+ pos 1)))))

(script-fu-register-filter
 "cycle-layer-visibility-prev"
 "Select Previous Layer Only"
 "Select the layer above the current layer, making it the only visible layer"
 "Edward Hutchins & Randall Sawyer"
 "Edward Hutchins & Randall Sawyer"
 "2009"
 "*"
 SF-ONE-DRAWABLE)

(script-fu-menu-register "cycle-layer-visibility-prev" "<Image>/Script-Fu/BgMask")

(script-fu-register-filter
 "cycle-layer-visibility-next"
 "Select Next Layer Only"
 "Select the layer below the current layer, making it the only visible layer"
 "Edward Hutchins & Randall Sawyer"
 "Edward Hutchins & Randall Sawyer"
 "2009"
 "*"
 SF-ONE-DRAWABLE)

(script-fu-menu-register "cycle-layer-visibility-next" "<Image>/Script-Fu/BgMask")
