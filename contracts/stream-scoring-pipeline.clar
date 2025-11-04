;; title: stream-scoring-pipeline
;; version: 1.0.0
;; summary: Deterministic risk scoring for streaming transactions.
;; description: Maintains weights, blacklists, and evaluation ledger. No external calls.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-INPUT-BOUNDS (err u401))
(define-constant ERR-NOT-FOUND (err u402))

(define-constant MAX-ID-LEN u64)
(define-constant MAX-TXID-LEN u64)
(define-constant MAX-COUNTRY-LEN u8)
(define-constant SCALE u1000) ;; fixed-point scale for weights

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; data vars
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var admin principal tx-sender)
(define-data-var revision uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Configurable linear model weights and rule thresholds (all scaled integers)
(define-map config
  { key: (string-utf8 32) }
  { value: int }
)

;; Blacklists
(define-map device-bl { id: (string-utf8 64) } { flagged: bool })
(define-map merchant-bl { id: (string-utf8 64) } { flagged: bool })

;; Transaction evaluation record
(define-map scores
  {
    tx-id: (string-utf8 64)
  }
  {
    amount: uint,
    country: (string-utf8 8),
    device-id: (string-utf8 64),
    merchant-id: (string-utf8 64),
    velocity: uint,
    rule-hit: bool,
    score: int,
    evaluated-by: principal,
    rev: uint
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (only-admin) (is-eq tx-sender (var-get admin)))

(define-private (inc-rev)
  (let ((r (var-get revision)))
    (var-set revision (+ r u1))
    (ok (+ r u1))))

(define-private (cfg-get (k (string-utf8 32)) (default int))
  (match (map-get? config { key: k })
    entry (get value entry)
    default))

(define-private (bounded-len-ok (s (string-utf8 64)) (max uint))
  (<= (len s) max))

(define-private (validate-inputs
  (tx-id (string-utf8 64))
  (country (string-utf8 8))
  (device-id (string-utf8 64))
  (merchant-id (string-utf8 64))
  (amount uint)
  (velocity uint))
  (and (bounded-len-ok tx-id MAX-TXID-LEN)
       (and (bounded-len-ok device-id MAX-ID-LEN)
            (and (bounded-len-ok merchant-id MAX-ID-LEN)
                 (<= (len country) MAX-COUNTRY-LEN)))))

(define-private (mul-scaled (x int) (y int))
  ;; (x * y) / SCALE
  (/ (* x y) (to-int SCALE)))

(define-private (compute-linear-score
  (amount uint)
  (velocity uint)
  (device-flag bool)
  (merchant-flag bool))
  (let (
        (w-amt (cfg-get u"w-amount" 100))
        (w-vel (cfg-get u"w-velocity" 150))
        (w-dev (cfg-get u"w-device-flag" 500))
        (w-mer (cfg-get u"w-merchant-flag" 400))
        (bias (cfg-get u"bias" 0))
        (amt (to-int amount))
        (vel (to-int velocity))
        (dev (if device-flag 1 0))
        (mer (if merchant-flag 1 0))
       )
(+ (+ (+ (+ (mul-scaled w-amt amt)
                 (mul-scaled w-vel vel))
              (mul-scaled w-dev dev))
           (mul-scaled w-mer mer))
       bias)))

(define-private (rule-triggered (amount uint) (velocity uint) (country (string-utf8 8)))
  (let ((amt-hi (to-uint (abs (cfg-get u"rule-amount-hi" 100000))))
        (vel-hi (to-uint (abs (cfg-get u"rule-velocity-hi" 50)))))
    (or (> amount amt-hi)
        (> velocity vel-hi)
        (is-eq country u"NK"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; public
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-admin (new-admin principal))
  (begin (asserts! (only-admin) ERR-NOT-AUTHORIZED) (var-set admin new-admin) (ok new-admin)))

(define-public (set-config (k (string-utf8 32)) (v int))
  (begin
    (asserts! (only-admin) ERR-NOT-AUTHORIZED)
    (map-set config { key: k } { value: v })
    (ok true)))

(define-public (set-device-flag (id (string-utf8 64)) (flag bool))
  (begin (asserts! (only-admin) ERR-NOT-AUTHORIZED)
    (map-set device-bl { id: id } { flagged: flag })
    (ok flag)))

(define-public (set-merchant-flag (id (string-utf8 64)) (flag bool))
  (begin (asserts! (only-admin) ERR-NOT-AUTHORIZED)
    (map-set merchant-bl { id: id } { flagged: flag })
    (ok flag)))

(define-public (evaluate
  (tx-id (string-utf8 64))
  (amount uint)
  (country (string-utf8 8))
  (device-id (string-utf8 64))
  (merchant-id (string-utf8 64))
  (velocity uint))
  (begin
    (asserts! (validate-inputs tx-id country device-id merchant-id amount velocity) ERR-INPUT-BOUNDS)
    (let (
          (dflag (default-to false (get flagged (map-get? device-bl { id: device-id }))))
          (mflag (default-to false (get flagged (map-get? merchant-bl { id: merchant-id }))))
          (rule (rule-triggered amount velocity country))
          (rev (unwrap-panic (inc-rev)))
          (score (compute-linear-score amount velocity dflag mflag))
         )
      (map-set scores { tx-id: tx-id }
        {
          amount: amount,
          country: country,
          device-id: device-id,
          merchant-id: merchant-id,
          velocity: velocity,
          rule-hit: rule,
          score: score,
          evaluated-by: tx-sender,
          rev: rev
        })
      (ok score))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-only
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-admin) (var-get admin))
(define-read-only (get-revision) (var-get revision))

(define-read-only (get-config (k (string-utf8 32)))
  (map-get? config { key: k }))

(define-read-only (get-score (tx-id (string-utf8 64)))
  (match (map-get? scores { tx-id: tx-id }) entry (ok entry) ERR-NOT-FOUND))

(define-read-only (is-device-flagged (id (string-utf8 64)))
  (default-to false (get flagged (map-get? device-bl { id: id }))))

(define-read-only (is-merchant-flagged (id (string-utf8 64)))
  (default-to false (get flagged (map-get? merchant-bl { id: id }))))

(define-read-only (defaults)
  {
    w-amount: (cfg-get u"w-amount" 100),
    w-velocity: (cfg-get u"w-velocity" 150),
    w-device-flag: (cfg-get u"w-device-flag" 500),
    w-merchant-flag: (cfg-get u"w-merchant-flag" 400),
    bias: (cfg-get u"bias" 0)
  })

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; private utils
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (abs (x int)) (if (>= x 0) x (- 0 x)))
