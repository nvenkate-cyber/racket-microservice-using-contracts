#lang racket

(require net/url
         json
         racket/port
         (for-syntax racket/base
                     racket/list
                     syntax/parse
                     racket/syntax))

(define url
  "http://transport.opendata.ch/v1/connections?from=Lausanne&to=Genève")

(define the-json
  (delay (call/input-url (string->url url) get-pure-port
                         (compose string->jsexpr port->string))))
(define (J) (force the-json))

(define (get j . keys)
  (for/fold ([j j]) ([k keys])
    (and (hash? j) (hash-ref j k #f))))

(define (connections) (or (get (J) 'connections) '()))

;; "00d00:37:00" -> 37  (minutes)
(define (duration-minutes c)
  (define m (regexp-match #px"(\\d+)d(\\d+):(\\d+):(\\d+)" (get c 'duration)))
  (if m
      (match-let ([(list _ d h mi _) (map string->number m)])
        (+ (* d 24 60) (* h 60) mi))
      +inf.0))

;; sections that are rides (journey non-null) rather than walks
(define (rides c)
  (filter (lambda (s) (get s 'journey)) (get c 'sections)))

(define (station-name stop) (get stop 'station 'name))


;; connections[*].duration -> pick the fastest -> read its sections

(define (fastest) (argmin duration-minutes (connections)))

(define (itinerary c)
  (for/list ([s (rides c)])
    (format "~a: ~a (plat ~a) -> ~a (plat ~a)"
            (get s 'journey 'name)
            (station-name (get s 'departure)) (get s 'departure 'platform)
            (station-name (get s 'arrival))   (get s 'arrival 'platform))))

(define (chain-a) (itinerary (fastest)))


;; connections[*].transfers -> connections with no change ->
;; their sections' journey names

(define (direct-trains)
  (for/list ([c (connections)] #:when (zero? (get c 'transfers)))
    (list (get c 'from 'departure)
          (map (lambda (s) (get s 'journey 'name)) (rides c)))))


;; Where do you change? Arrival station of every ride except the last
;; (sections path), listed per connection.

(define (change-stations c)
  (define r (rides c))
  (if (< (length r) 2)
      '()
      (map (lambda (s) (station-name (get s 'arrival))) (drop-right r 1))))

(define (chain-c)
  (for/list ([c (connections)])
    (cons (get c 'from 'departure) (change-stations c))))