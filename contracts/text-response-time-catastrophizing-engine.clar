;; title: text-response-time-catastrophizing-engine
;; version: 1.0
;; summary: Converts 20-minute reply delays into relationship apocalypse probability calculations
;; description: Analyzes communication delays and generates anxiety multipliers with doom predictions

;; Error codes
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_INVALID_DELAY (err u402))
(define-constant ERR_USER_NOT_FOUND (err u404))
(define-constant ERR_CALCULATION_OVERFLOW (err u500))

;; Constants for anxiety calculation
(define-constant BASE_ANXIETY_MULTIPLIER u10)
(define-constant CATASTROPHIC_THRESHOLD_MINUTES u20)
(define-constant DOOM_PROBABILITY_BASE u50)
(define-constant MAX_ANXIETY_SCORE u10000)
(define-constant MINUTES_PER_HOUR u60)
(define-constant HOURS_PER_DAY u24)

;; Data variables
(define-data-var total-analyzed-delays uint u0)
(define-data-var global-anxiety-average uint u0)
(define-data-var catastrophic-events-count uint u0)
(define-data-var contract-owner principal tx-sender)

;; User communication tracking
(define-map user-communication-patterns
  principal
  {
    total-messages: uint,
    total-delay-minutes: uint,
    average-response-time: uint,
    anxiety-score: uint,
    doom-probability: uint,
    last-message-timestamp: uint,
    catastrophic-interpretations: uint
  }
)

;; Communication events log
(define-map communication-events
  { user: principal, event-id: uint }
  {
    message-sent-time: uint,
    response-received-time: uint,
    delay-minutes: uint,
    anxiety-multiplier: uint,
    catastrophic-scenario: (string-ascii 200),
    doom-prediction: uint
  }
)

;; Event counter for unique IDs
(define-data-var next-event-id uint u1)

;; Public function to analyze response delay and generate anxiety
(define-public (analyze-response-delay (delay-minutes uint) (scenario (string-ascii 200)))
  (let (
    (caller tx-sender)
    (current-patterns (default-to 
      { total-messages: u0, total-delay-minutes: u0, average-response-time: u0,
        anxiety-score: u0, doom-probability: u0, last-message-timestamp: u0,
        catastrophic-interpretations: u0 }
      (map-get? user-communication-patterns caller)
    ))
    (anxiety-multiplier (calculate-anxiety-multiplier delay-minutes))
    (current-event-id (var-get next-event-id))
  )
    (asserts! (> delay-minutes u0) ERR_INVALID_DELAY)
    
    ;; Record the communication event
    (map-set communication-events
      { user: caller, event-id: current-event-id }
      {
        message-sent-time: (if (> burn-block-height delay-minutes) (- burn-block-height delay-minutes) u0),
        response-received-time: burn-block-height,
        delay-minutes: delay-minutes,
        anxiety-multiplier: anxiety-multiplier,
        catastrophic-scenario: scenario,
        doom-prediction: (calculate-doom-probability delay-minutes)
      }
    )
    
    ;; Update user patterns
    (let (
      (new-total-messages (+ (get total-messages current-patterns) u1))
      (new-total-delay (+ (get total-delay-minutes current-patterns) delay-minutes))
      (new-average (/ new-total-delay new-total-messages))
      (new-anxiety-score (if (> (+ (get anxiety-score current-patterns) anxiety-multiplier) MAX_ANXIETY_SCORE)
                           MAX_ANXIETY_SCORE
                           (+ (get anxiety-score current-patterns) anxiety-multiplier)))
      (new-doom-prob (calculate-doom-probability delay-minutes))
      (new-catastrophic-count (+ (get catastrophic-interpretations current-patterns) 
                               (if (>= delay-minutes CATASTROPHIC_THRESHOLD_MINUTES) u1 u0)))
    )
      (map-set user-communication-patterns caller
        {
          total-messages: new-total-messages,
          total-delay-minutes: new-total-delay,
          average-response-time: new-average,
          anxiety-score: new-anxiety-score,
          doom-probability: new-doom-prob,
          last-message-timestamp: burn-block-height,
          catastrophic-interpretations: new-catastrophic-count
        }
      )
    )
    
    ;; Update global counters
    (var-set total-analyzed-delays (+ (var-get total-analyzed-delays) u1))
    (var-set next-event-id (+ current-event-id u1))
    
    ;; Update catastrophic events if threshold exceeded
    (if (>= delay-minutes CATASTROPHIC_THRESHOLD_MINUTES)
      (var-set catastrophic-events-count (+ (var-get catastrophic-events-count) u1))
      true
    )
    
    (ok {
      anxiety-multiplier: anxiety-multiplier,
      doom-probability: (calculate-doom-probability delay-minutes),
      catastrophic-interpretation: scenario,
      event-id: current-event-id
    })
  )
)

;; Generate catastrophic relationship doom prediction
(define-public (predict-relationship-doom (base-delay uint) (additional-factors uint))
  (let (
    (caller tx-sender)
    (user-patterns (unwrap! (map-get? user-communication-patterns caller) ERR_USER_NOT_FOUND))
    (base-doom (calculate-doom-probability base-delay))
    (pattern-modifier (/ (get catastrophic-interpretations user-patterns) u10))
    (final-doom (if (> (+ base-doom additional-factors pattern-modifier) u100)
                  u100
                  (+ base-doom additional-factors pattern-modifier)))
  )
    (ok {
      base-doom-probability: base-doom,
      pattern-influenced-doom: final-doom,
      catastrophic-scenarios: (get catastrophic-interpretations user-patterns),
      recommendation: (if (> final-doom u75) "Relationship definitely doomed" "Proceed with maximum anxiety")
    })
  )
)

;; Record a communication event with timestamp
(define-public (record-communication-event (sent-time uint) (received-time uint))
  (let (
    (delay-minutes (if (> received-time sent-time) (- received-time sent-time) u0))
    (default-scenario "Standard communication delay catastrophizing")
  )
    (asserts! (> delay-minutes u0) ERR_INVALID_DELAY)
    (analyze-response-delay delay-minutes default-scenario)
  )
)

;; Get user's current anxiety score and statistics
(define-read-only (get-anxiety-score (user principal))
  (match (map-get? user-communication-patterns user)
    patterns (ok {
      anxiety-score: (get anxiety-score patterns),
      doom-probability: (get doom-probability patterns),
      total-messages: (get total-messages patterns),
      average-response-time: (get average-response-time patterns),
      catastrophic-interpretations: (get catastrophic-interpretations patterns)
    })
    ERR_USER_NOT_FOUND
  )
)

;; Get specific communication event details
(define-read-only (get-communication-event (user principal) (event-id uint))
  (map-get? communication-events { user: user, event-id: event-id })
)

;; Get global statistics for maximum anxiety validation
(define-read-only (get-global-anxiety-stats)
  (ok {
    total-analyzed-delays: (var-get total-analyzed-delays),
    global-anxiety-average: (var-get global-anxiety-average),
    catastrophic-events: (var-get catastrophic-events-count),
    anxiety-efficiency: (if (> (var-get total-analyzed-delays) u0)
                         (/ (* (var-get catastrophic-events-count) u100) (var-get total-analyzed-delays))
                         u0)
  })
)

;; Calculate relationship doom probability based on delay
(define-read-only (calculate-doom-probability (delay-minutes uint))
  (if (<= delay-minutes u5)
    u10  ;; Low doom for quick responses
    (if (<= delay-minutes u15)
      (+ DOOM_PROBABILITY_BASE (/ delay-minutes u2))  ;; Moderate doom
      (if (<= delay-minutes u60)
        (+ DOOM_PROBABILITY_BASE (* delay-minutes u2))  ;; High doom
        u99  ;; Near certain doom for delays over 1 hour
      )
    )
  )
)

;; Private function to calculate anxiety multiplier
(define-private (calculate-anxiety-multiplier (delay-minutes uint))
  (if (<= delay-minutes u5)
    BASE_ANXIETY_MULTIPLIER
    (if (<= delay-minutes CATASTROPHIC_THRESHOLD_MINUTES)
      (+ BASE_ANXIETY_MULTIPLIER (* delay-minutes u3))
      (* BASE_ANXIETY_MULTIPLIER delay-minutes)
    )
  )
)

;; Generate personalized catastrophic scenario text
(define-read-only (generate-catastrophic-scenario (delay-minutes uint))
  (if (<= delay-minutes u10)
    "They're probably just busy, but what if they're reconsidering everything?"
    (if (<= delay-minutes CATASTROPHIC_THRESHOLD_MINUTES)
      "This delay means they're clearly losing interest and planning their exit"
      "Radio silence this long can only mean total relationship apocalypse"
    )
  )
)

