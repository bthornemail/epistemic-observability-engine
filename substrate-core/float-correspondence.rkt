#lang racket/base

;; Dimensional-Numerical Float Correspondence
;; Package A: Core substrate layer
;; Implements virtual 0D/3D ↔ float exponent/mantissa correspondence
;; Based on: Dimensional-Numerical Correspondence documentation

(require "../kernel-spec.rkt"
         racket/flonum
         racket/match)

(provide
 ;; Float correspondence structure
 Float-Correspondence Float-Correspondence?
 Float-Correspondence-sign Float-Correspondence-exponent Float-Correspondence-mantissa
 ;; Dimensional collapse/expansion
 float->rational
 rational->float
 ;; Virtual dimension extraction
 virtual-0d-exponent
 virtual-3d-mantissa
 ;; Float construction
 make-float-correspondence
 float-correspondence->float)

;; ==============================================================================
;; Float Correspondence Structure
;; ==============================================================================
;; Virtual 0D (exponent) and 3D (mantissa) ↔ Float structure
;;
;; - sign: 1D direction (real)
;; - exponent: 0D scale reference (virtual, whole numbers)
;; - mantissa: 3D unique precision (virtual, natural numbers)

;; Note: Float-Correspondence struct is defined in kernel-spec.rkt

;; ==============================================================================
;; Constructor
;; ==============================================================================

(define (make-float-correspondence sign exponent mantissa)
  "Create Float-Correspondence from components"
  (Float-Correspondence sign exponent mantissa))

;; ==============================================================================
;; Dimensional Collapse: Virtual → Rational
;; ==============================================================================

(define (float->rational f)
  "Dimensional collapse: virtual → rational
   
   0D (exponent) × 3D (mantissa) → Rational (observable)
   
   Formula: value = sign × 2^(exponent - bias) × (1 + mantissa/2^23)
   For IEEE 754 single precision: bias = 127, mantissa bits = 23"
  (if (Float-Correspondence? f)
      (let* ((sign (Float-Correspondence-sign f))
             (exponent (Float-Correspondence-exponent f))
             (mantissa (Float-Correspondence-mantissa f))
             (bias 127)
             (mantissa-bits 23)
             (scale (expt 2 (- exponent bias)))
             (precision (+ 1.0 (/ mantissa (expt 2 mantissa-bits)))))
        (* sign scale precision))
      (if (flonum? f)
          (let ((bits (integer-bytes->integer (real->floating-point-bytes f 4) #f #t)))
            (float->rational (bits->float-correspondence bits)))
          (error 'float->rational "Expected Float-Correspondence or flonum: ~a" f))))

(define (bits->float-correspondence bits)
  "Convert IEEE 754 bits to Float-Correspondence"
  (let* ((sign-bit (bitwise-and bits (arithmetic-shift 1 31)))
         (sign (if (= sign-bit 0) 1.0 -1.0))
         (exponent-bits (bitwise-and (arithmetic-shift bits -23) #xFF))
         (mantissa-bits (bitwise-and bits #x7FFFFF)))
    (Float-Correspondence sign exponent-bits mantissa-bits)))

;; ==============================================================================
;; Dimensional Expansion: Rational → Virtual
;; ==============================================================================

(define (rational->float r)
  "Dimensional expansion: rational → virtual
   
   Rational (observable) → 0D (exponent) + 3D (mantissa) (virtual)"
  (if (rational? r)
      (let* ((abs-r (abs r))
             (sign (if (< r 0) -1.0 1.0))
             ;; Find exponent (0D virtual)
             (exponent (inexact->exact (floor (log2 abs-r))))
             (bias 127)
             (normalized-exponent (+ exponent bias))
             ;; Extract mantissa (3D virtual)
             (normalized-value (/ abs-r (expt 2 exponent)))
             (mantissa-fraction (- normalized-value 1.0))
             (mantissa (inexact->exact (round (* mantissa-fraction (expt 2 23))))))
        (Float-Correspondence sign normalized-exponent mantissa))
      (error 'rational->float "Expected rational number: ~a" r)))

(define (log2 x)
  "Compute base-2 logarithm"
  (/ (log x) (log 2)))

;; ==============================================================================
;; Note: float->dimensions and dimensions->float are in dimensions.rkt
;; to avoid circular dependencies
;; ==============================================================================
;; Virtual Dimension Extraction
;; ==============================================================================

(define (virtual-0d-exponent f)
  "Extract 0D virtual component (exponent) from float.
   
   The exponent represents the scale reference point (virtual 0D)."
  (if (Float-Correspondence? f)
      (Float-Correspondence-exponent f)
      (if (flonum? f)
          (let ((bits (integer-bytes->integer (real->floating-point-bytes f 4) #f #t)))
            (Float-Correspondence-exponent (bits->float-correspondence bits)))
          (error 'virtual-0d-exponent "Expected Float-Correspondence or flonum: ~a" f))))

(define (virtual-3d-mantissa f)
  "Extract 3D virtual component (mantissa) from float.
   
   The mantissa represents unique precision (virtual 3D space)."
  (if (Float-Correspondence? f)
      (Float-Correspondence-mantissa f)
      (if (flonum? f)
          (let ((bits (integer-bytes->integer (real->floating-point-bytes f 4) #f #t)))
            (Float-Correspondence-mantissa (bits->float-correspondence bits)))
          (error 'virtual-3d-mantissa "Expected Float-Correspondence or flonum: ~a" f))))

;; ==============================================================================
;; Float Conversion
;; ==============================================================================

(define (float-correspondence->float f)
  "Convert Float-Correspondence to actual flonum"
  (let* ((rational-value (float->rational f))
         (flonum-value (exact->inexact rational-value)))
    flonum-value))

