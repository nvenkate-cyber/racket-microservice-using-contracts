#lang racket
(require net/url
         json
         racket/port
         (for-syntax racket/base
                     racket/list
                     syntax/parse
                     racket/syntax))

(begin-for-syntax
  (define-syntax-class path-step
    (pattern (kind:id key:expr)
             #:fail-unless (memq (syntax-e #'kind) '(at each get))
             "expected (at key), (each key) or (get key)"))

  (define-syntax-class contract
    #:description "contract hierarchy"
    #:attributes ()
    (pattern ((~datum hierarchy/c)
              [step:path-step (~optional (~seq #:name name:id #:contract ctc:expr))
                              (~optional (~seq #:arg arg-ctc:expr #:where where:expr))]))
    (pattern ((~datum hierarchy/c)
              [step:path-step (~optional (~seq #:name name:id #:contract ctc:expr))
                              (~optional (~seq #:arg arg-ctc:expr #:where where:expr))]
              [child:contract ...])))

  ;; path: list of (kind-symbol . key-syntax), root first
  (define (build-expr path e)
    (cond
      [(null? path) e]
      [else
       (define kind (car (car path)))
       (define key  (cdr (car path)))
       (define next #`(hash-ref #,e #,key))
       (if (eq? kind 'each)
           (with-syntax ([(x) (generate-temporaries '(x))])
             #`(map (lambda (x) #,(build-expr (cdr path) #'x)) #,next))
           (build-expr (cdr path) next))]))
  
  (define (build-expr-arg path e where arg)
    (cond
      [(null? path) e]
      [else
       (define kind (car (car path)))
       (define key  (cdr (car path)))
       (define next #`(hash-ref #,e #,key))
       (if (eq? kind 'each)
           (with-syntax ([(x) (generate-temporaries '(x))])
             #`(map (lambda (x) #,(build-expr-arg (cdr path) #'x where arg))
                    (filter (lambda (x) (#,where x #,arg)) #,next)))
           (build-expr-arg (cdr path) next where arg))]))


  ;; (define name (delay <expr over (force json)>))
  (define (make-def name-str ctc-stx path json-id)
    (define name (format-id json-id "~a" name-str))
    (define body #`(thunk #,(build-expr path #`(#,json-id))))
    #`(define/contract #,name (-> #,ctc-stx)
            #,body))
  
  (define (make-def-arg name-str ctc-stx arg-ctc where path json-id)
    (define name (format-id json-id "~a" name-str))
    (define arg (car (generate-temporaries '(arg))))
    #`(define/contract #,name (-> #,arg-ctc #,ctc-stx)
            (lambda (#,arg)
              #,(build-expr-arg path #`(#,json-id) where arg))))
    

  ;; returns a list of (define ...) forms
  (define (process-hierarchy h path json-id)
    (syntax-parse h
      [((~datum hierarchy/c)
        [step:path-step (~optional (~seq #:name name:id #:contract ctc:expr))
                        (~optional (~seq #:arg arg-ctc:expr #:where where:expr))])
       (define new-path
         (append path (list (cons (syntax-e #'step.kind) #'step.key))))
       (if (and (attribute name) (attribute arg-ctc))
           ;; make-def which takes arg info and uses that to provide info
           (list (make-def-arg (attribute name) (attribute ctc)
                     (attribute arg-ctc) (attribute where) new-path json-id))
           (if (attribute name)
               (list (make-def (syntax-e #'name) #'ctc new-path json-id))
               '()))]
      [((~datum hierarchy/c)
        [step:path-step (~optional (~seq #:name name:id #:contract ctc:expr))
                        (~optional (~seq #:arg arg-ctc:expr #:where where:expr))]
        [child ...])
       (define new-path
         (append path (list (cons (syntax-e #'step.kind) #'step.key))))
       (append
        (if (and (attribute name) (attribute arg-ctc))
           ;; make-def which takes arg info and uses that to provide info
           (list (make-def-arg (attribute name) (attribute ctc)
                     (attribute arg-ctc) (attribute where) new-path json-id))
           (if (attribute name)
               (list (make-def (syntax-e #'name) #'ctc new-path json-id))
               '()))
        (append-map (lambda (c) (process-hierarchy c new-path json-id))
                    (syntax->list #'(child ...))))])))

(define-syntax (define-hierarchy stx)
  (syntax-parse stx
    [(_ api-url:str h:contract)
     (define json-id (datum->syntax stx 'json))
     #`(begin
         (define #,json-id
           (thunk
             (call/input-url (string->url api-url) get-pure-port
                             (compose string->jsexpr port->string))))
         #,@(process-hierarchy #'h '() json-id))]))

(define-hierarchy
  "https://site.web.api.espn.com/apis/site/v2/sports/football/nfl/summary?region=us&lang=en&contentorigin=espn&event=401772984"
  (hierarchy/c
   [(at 'boxscore)]
   [(hierarchy/c
     [(each 'teams) #:name getTeams #:contract (listof jsexpr?)]
     [(hierarchy/c
       [(get 'homeAway) #:name getPillarName
                        #:contract (listof string?)
                        #:arg string?
                        #:where (lambda (team id)
                           (equal? (hash-ref (hash-ref team 'team) 'id) id))])
      (hierarchy/c
       [(at 'team)]
       [(hierarchy/c
         [(get 'name) #:name getTeamNames #:contract (listof string?)])
       (hierarchy/c
         [(get 'id) #:name getTeamIds #:contract (listof string?)])])])]))

(getPillarName "25")   ; '("away" "home")
(getTeamNames)    ; '("49ers" "Seahawks")

;; chain: get team_ids from teams, use teamId to get 

; write small programs that get information
; graphQL
; web ontologies (amazon)


; whip paper
; rewrite programs here