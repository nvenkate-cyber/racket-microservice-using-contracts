#lang racket
(require net/url
         json
         (for-syntax syntax/parse))

(begin-for-syntax
  (define-syntax-class path-step
    (pattern ((~literal at) key:expr))
    (pattern ((~literal each) key:expr))
    (pattern ((~literal get) key:expr)))

  (define-syntax-class contract
        #:description "contract hierarchy"
        (pattern #:empty)
        (pattern ((~literal hierarchy/c)
                  [name:str]
                  [step:path-step ...]
                  [type:expr]
                  [next:contract]))))

(define-syntax (foo stx)
   (syntax-parse stx
    [(_ [] json-expr) #'json-expr] ;; return empty
    [(_ [step:path-step rest:path-step ...] json-expr)
     (syntax-parse #'step
       [((~literal each) key) ; for each
           #'(map (lambda (x) (foo [rest ...] x)) (hash-ref json-expr 'key))]
       [((~literal at) key)
           #'(foo [rest ...] (hash-ref json-expr 'key))]
       [((~literal get) key) ; get value
           #'(hash-ref json-expr 'key)])]))

(define url "https://site.web.api.espn.com/apis/site/v2/sports/football/nfl/summary?region=us&lang=en&contentorigin=espn&event=401772984")
(define json
    (call/input-url (string->url url)
            get-pure-port
            (compose string->jsexpr port->string)))

(foo [(at boxscore) (each teams) (get homeAway)] json)
; (foo [] json) ; returns original json