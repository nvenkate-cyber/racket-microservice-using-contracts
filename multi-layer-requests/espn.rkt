#lang racket

(require net/url
         json
         racket/port
         (for-syntax racket/base
                     racket/list
                     syntax/parse
                     racket/syntax))

(define url
  "https://site.web.api.espn.com/apis/site/v2/sports/football/nfl/summary?region=us&lang=en&contentorigin=espn&event=401772984")

(define the-json
  (delay (call/input-url (string->url url) get-pure-port
                         (compose string->jsexpr port->string))))
(define (J) (force the-json))

(define (get j . keys)
  (for/fold ([j j]) ([k keys])
    (and (hash? j) (hash-ref j k #f))))


;; boxscore.teams  ->  id / name / homeAway   (the lookup table for the rest)

(define (teams)
  (for/list ([t (get (J) 'boxscore 'teams)])
    (hash 'id    (get t 'team 'id)
          'name  (get t 'team 'displayName)
          'abbr  (get t 'team 'abbreviation)
          'side  (get t 'homeAway))))        ; "home" / "away"


;; team id (boxscore.teams) -> that team's passers (boxscore.players)

(define (players-of team-id)
  (for/first ([p (get (J) 'boxscore 'players)]
              #:when (equal? (get p 'team 'id) team-id))
    p))

(define (category team-id cat-name)
  (for/first ([c (get (players-of team-id) 'statistics)]
              #:when (equal? (get c 'name) cat-name))
    c))

;; Decode an athlete's positional `stats` list using the category's `keys`
;; (two different paths in the same document: keys <-> stats).
(define (passers team-id)
  (define cat (category team-id "passing"))
  (for/list ([a (get cat 'athletes)])
    (cons (get a 'athlete 'displayName)
          (for/hash ([k (get cat 'keys)] [v (get a 'stats)])
            (values k v)))))

(define (chain-a)
  (for/list ([t (teams)])
    (cons (hash-ref t 'name) (passers (hash-ref t 'id)))))