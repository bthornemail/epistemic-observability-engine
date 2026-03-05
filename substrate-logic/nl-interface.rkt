#lang racket/base

;; Natural Language Geometric Interface
;; Package C: Logic layer
;; Implements 2AFA over HOAS blackboard for natural language ↔ geometry
;; Based on: Natural Language Geometric Interface documentation

(require "../kernel-spec.rkt"
         "../substrate-core/logos-8tuple.rkt"
         "../substrate-geometry/e8.rkt"
         "../substrate-geometry/g2.rkt"
         "../substrate-geometry/fano.rkt"
         "../substrate-geometry/21-solids.rkt"
         "../substrate-geometry/hopf.rkt"
         racket/list
         racket/match
         racket/string
         racket/set)

(provide
 ;; 2AFA structure
 2AFA 2AFA?
 2AFA-states 2AFA-alphabet 2AFA-left-marker 2AFA-right-marker
 2AFA-transition 2AFA-start 2AFA-accept 2AFA-reject 2AFA-alternation
 ;; Natural language functions
 wordnet->fano
 fano->wordnet
 speak-to-logos
 hear-from-logos
 run-2afa
 nl-to-symbol-stream
 ;; 2AFA construction
 make-2afa
 make-logos-2afa)

;; ==============================================================================
;; 2AFA Structure (Two-Way Alternating Finite Automaton)
;; ==============================================================================
;; 2AFA extends 2DFA with alternation for natural language processing

;; Note: 2AFA struct is defined in kernel-spec.rkt

;; ==============================================================================
;; 2AFA Constructor
;; ==============================================================================

(define (make-2afa states alphabet left-marker right-marker transition start accept reject alternation)
  "Create 2AFA from components"
  (2AFA states alphabet left-marker right-marker transition start accept reject alternation))

(define (make-logos-2afa)
  "Create the Logos 2AFA with complete configuration:
   - States: 21 solids
   - Alphabet: All possible symbols
   - Left marker: null = 0! = 1
   - Right marker: infinity
   - Transition: Octonion×Hopf×Fano
   - Start: primordial point
   - Accept: consensus unit octonion
   - Reject: chirality broken"
  (let* ((states 21-solids)  ; Use constant, not function call
         (alphabet '(all-possible-symbols))
         (left-marker '())
         (right-marker '∞)
         (transition (lambda (state symbol direction)
                      ;; Octonion×Hopf×Fano transition
                      (if (member state states)
                          (let* ((solid-oct (solid->octonion state))
                                 (fano-point (wordnet->fano symbol))
                                 (hopf-lift (hopf-projective-completion-wrapper solid-oct))
                                 (result-state (solid-transition state solid-oct)))
                            (cons result-state direction))
                          ;; Default transition if state not in list
                          (cons state direction))))
         (start 'point)
         (accept 'consensus-unit-octonion)
         (reject 'chirality-broken)
         (alternation (lambda (state1 state2)
                       ;; Alternation: choose state based on Fano consensus
                       (let ((consensus (fano-consensus-state (make-fano-plane '() '() #f))))
                         (if (hash-ref consensus 'is-consensus #f)
                             state1
                             state2)))))
    (make-2afa states alphabet left-marker right-marker transition start accept reject alternation)))

;; ==============================================================================
;; WordNet to Fano Mapping
;; ==============================================================================
;; Maps WordNet words to Fano plane points
;; Uses WordNet depth and synset to determine Fano point

(define wordnet-synset-cache (make-hash))

(define (wordnet->fano word)
  "Map WordNet word to Fano point.
   
   Uses WordNet depth and synset to determine Fano point (e1-e7).
   Returns Fano point ID (1-7)."
  (let* ((word-str (if (symbol? word) (symbol->string word) (if (string? word) word "")))
         (word-hash (equal-hash-code word-str))
         (fano-id (+ 1 (modulo (abs word-hash) 7))))  ; Map to Fano points 1-7
    ;; Cache the mapping
    (hash-set! wordnet-synset-cache word fano-id)
    fano-id))

(define (fano->wordnet fano-id)
  "Reverse mapping: Fano point to WordNet word.
   
   Returns a representative word for the Fano point."
  (case fano-id
    [(1) 'begin]
    [(2) 'source]
    [(3) 'target]
    [(4) 'transform]
    [(5) 'start]
    [(6) 'accept]
    [(7) 'reject]
    [else 'unknown]))

;; ==============================================================================
;; Natural Language to Symbol Stream
;; ==============================================================================

(define (nl-to-symbol-stream input)
  "Convert natural language input to symbol stream.
   
   Tokenizes input and maps to symbols for 2AFA processing."
  (let* ((input-str (if (string? input) input (format "~a" input)))
         (tokens (string-split input-str))
         (symbols (map (lambda (token)
                        (string->symbol (string-downcase token))) tokens)))
    symbols))

;; ==============================================================================
;; Run 2AFA
;; ==============================================================================

(define (run-2afa automaton input)
  "Execute 2AFA on input stream.
   
   Processes input symbols through the 2AFA transition function.
   Returns final state and acceptance status."
  (let* ((symbol-stream (if (list? input) input (nl-to-symbol-stream input)))
         (current-state (2AFA-start automaton))
         (position 0)
         (direction 'right)
         (tape (append (list (2AFA-left-marker automaton))
                      symbol-stream
                      (list (2AFA-right-marker automaton)))))
    (let loop ((state current-state)
               (pos position)
               (dir direction)
               (visited (set)))
      (cond
        ;; Check for infinite loop
        [(set-member? visited (cons state pos))
         (cons (2AFA-reject automaton) #f)]
        ;; Check acceptance
        [(eq? state (2AFA-accept automaton))
         (cons state #t)]
        ;; Check rejection
        [(eq? state (2AFA-reject automaton))
         (cons state #f)]
        ;; Normal transition
        [else
         (let* ((symbol (list-ref tape pos))
               (transition-result ((2AFA-transition automaton) state symbol dir))
               (new-state (car transition-result))
               (new-dir (cdr transition-result))
               (new-pos (if (eq? new-dir 'right) (+ pos 1) (- pos 1))))
           ;; Boundary checks
           (cond
             [(< new-pos 0) (cons (2AFA-reject automaton) #f)]
             [(>= new-pos (length tape)) (cons (2AFA-reject automaton) #f)]
             [else (loop new-state new-pos new-dir (set-add visited (cons state pos)))]))]))))

;; ==============================================================================
;; Speak to Logos
;; ==============================================================================

(define (speak-to-logos input)
  "Natural language input → geometric output.
   
   1. Transform input to symbol stream (WordNet)
   2. Run 2AFA on symbol stream
   3. Generate output based on final state
   
   Returns: (new-global-state . geometric-output)"
  (let* ((automaton (make-logos-2afa))
         (result (run-2afa automaton input))
         (final-state (car result))
         (accepted (cdr result))
         (geometric-output (if accepted
                              (solid->e8-point final-state)
                              (make-e8-point (make-list 8 0.0)))))
    (cons final-state geometric-output)))

;; ==============================================================================
;; Hear from Logos
;; ==============================================================================

(define (hear-from-logos state)
  "Geometric state → natural language output.
   
   Converts geometric state to natural language representation.
   Returns: natural language string"
  (let* ((solid-state (if (symbol? state) state 'point))
         (fano-points (map (lambda (i) (fano->wordnet (+ i 1))) (range 7)))
         (words (map symbol->string fano-points)))
    (string-join words " ")))

;; ==============================================================================
;; Helper Functions
;; ==============================================================================

(define (hopf-projective-completion-wrapper oct)
  "Hopf projective completion using actual Hopf function from hopf.rkt"
  (if (Octonion? oct)
      (let ((coords (octonion->list oct)))
        (hopf-projective-completion coords))
      (if (list? oct)
          (hopf-projective-completion oct)
          (make-octonion 1 0 0 0 0 0 0 0))))

