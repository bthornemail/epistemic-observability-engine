#lang racket/base

;; Deterministic Kernel Scheduler
;; Package A: Core substrate layer
;; Takes input CID, runs Transform, produces output CID, logs ProvenanceRecord

(require "../kernel-spec.rkt"
         "cbs.rkt"
         "provenance.rkt"
         racket/contract)

(provide
 (contract-out
  [kernel-execute (-> CBS-ID? string? transform? CBS-ID?)]
  [kernel-transform (-> CBS-ID? string? transform? CBS-ID?)]
  [transform? (-> any/c boolean?)]))
  
;; Transform predicate: checks if value is a procedure that takes one CBS-ID and returns one CBS-ID
(define (transform? x)
  "Check if x is a valid transform function (procedure taking 1 CBS-ID argument, returning 1 CBS-ID)"
  (and (procedure? x)
       (procedure-arity-includes? x 1)))

;; Execute kernel operation: input CID -> Transform -> output CID -> ProvenanceRecord
(define (kernel-execute input-cid transform-id transform-fn)
  "Execute transform and record provenance"
  (let* ((output-cid (transform-fn input-cid))
         (record (Provenance-Record (list input-cid)
                                    transform-id
                                    output-cid)))
    (record-provenance record)
    output-cid))

;; Kernel transform wrapper
(define (kernel-transform input-cid transform-id transform-fn)
  "Wrapper for kernel-execute with automatic transform ID"
  (kernel-execute input-cid transform-id transform-fn))














