; A metacircular evaluator after SICP 4.1, run by this interpreter.
;
; It follows the book's structure, with one difference. The book keeps a
; frame as a pair of lists and adds or changes a binding with set-car! and
; set-cdr!. Lists here are BEAM lists, which cannot change, so a frame is a
; message-passing object (SICP 3.1) that changes its own variable lists
; with set!. Try it:
;
;   scheme := Main start
;   scheme load: "scheme/metacircular.scm"
;   scheme eval: "(run '(begin (define (sq x) (* x x)) (sq 12)))"
;
; or give it a program to read and run with the driver loop:
;
;   scheme input: "(define (sq x) (* x x)) (sq 12)"
;   scheme eval: "(driver-loop)"
;   scheme output

(define (make-frame vars vals)
  (define (scan vs xs name)
    (cond ((null? vs) '())
          ((eq? (car vs) name) (list (car xs)))
          (else (scan (cdr vs) (cdr xs) name))))
  (lambda (message name value)
    (cond ((eq? message 'lookup) (scan vars vals name))
          ((eq? message 'define)
           (set! vars (cons name vars))
           (set! vals (cons value vals))
           'ok)
          (else (error "Unknown frame operation" message)))))

(define (extend-environment vars vals base-env)
  (cons (make-frame vars vals) base-env))

(define (lookup-variable-value var env)
  (if (null? env)
      (error "Unbound variable" var)
      (let ((found ((car env) 'lookup var '())))
        (if (null? found)
            (lookup-variable-value var (cdr env))
            (car found)))))

(define (define-variable! var value env)
  ((car env) 'define var value))

(define (tagged-list? exp tag)
  (and (pair? exp) (eq? (car exp) tag)))

(define (self-evaluating? exp)
  (or (number? exp) (string? exp) (boolean? exp)))

(define (true? x) (not (eq? x #f)))

(define (m-eval exp env)
  (cond ((self-evaluating? exp) exp)
        ((symbol? exp) (lookup-variable-value exp env))
        ((tagged-list? exp 'quote) (cadr exp))
        ((tagged-list? exp 'if)
         (if (true? (m-eval (cadr exp) env))
             (m-eval (caddr exp) env)
             (m-eval (cadddr exp) env)))
        ((tagged-list? exp 'lambda)
         (make-procedure (cadr exp) (cddr exp) env))
        ((tagged-list? exp 'define) (eval-definition exp env))
        ((tagged-list? exp 'begin) (eval-sequence (cdr exp) env))
        ((pair? exp)
         (m-apply (m-eval (car exp) env)
                  (map (lambda (operand) (m-eval operand env)) (cdr exp))))
        (else (error "Unknown expression type" exp))))

(define (eval-sequence exps env)
  (if (null? (cdr exps))
      (m-eval (car exps) env)
      (begin (m-eval (car exps) env)
             (eval-sequence (cdr exps) env))))

(define (eval-definition exp env)
  (if (symbol? (cadr exp))
      (define-variable! (cadr exp) (m-eval (caddr exp) env) env)
      (define-variable! (car (cadr exp))
                        (make-procedure (cdr (cadr exp)) (cddr exp) env)
                        env)))

(define (make-procedure params body env) (list 'procedure params body env))

(define (primitive-procedure proc) (list 'primitive proc))

(define (m-apply proc args)
  (cond ((tagged-list? proc 'primitive) (apply (cadr proc) args))
        ((tagged-list? proc 'procedure)
         (eval-sequence (caddr proc)
                        (extend-environment (cadr proc) args (cadddr proc))))
        (else (error "Unknown procedure type" proc))))

(define the-global-environment
  (extend-environment
   '(+ - * = < car cdr cons null? list)
   (map primitive-procedure (list + - * = < car cdr cons null? list))
   '()))

(define (run exp) (m-eval exp the-global-environment))

; Read expressions from the session's input and print the value of each,
; until the input runs out.
(define (driver-loop)
  (let ((input (read)))
    (if (eof-object? input)
        'done
        (begin (display (run input))
               (newline)
               (driver-loop)))))
