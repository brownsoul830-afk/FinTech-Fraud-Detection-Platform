;; title: graph-feature-service
;; version: 1.0.0
;; summary: Registry of scaled int embeddings and simple link counts.
;; description: Upserts embeddings for devices, merchants, identities; provides similarity helpers.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-NOT-AUTHORIZED (err u500))
(define-constant ERR-INPUT-BOUNDS (err u501))
(define-constant ERR-NOT-FOUND (err u502))

(define-constant MAX-ID-LEN u64)
(define-constant MAX-VEC-LEN 64)
(define-constant SCALE u1000)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; data vars
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var admin principal tx-sender)
(define-data-var revision uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-map embeddings
  { kind: (string-utf8 16), id: (string-utf8 64) }
  { vec: (list 64 int), dim: uint, norm: int, updated-by: principal, rev: uint }
)

(define-map links
  { a-kind: (string-utf8 16), a-id: (string-utf8 64), b-kind: (string-utf8 16), b-id: (string-utf8 64) }
  { count: uint }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (only-admin) (is-eq tx-sender (var-get admin)))

(define-private (inc-rev)
  (let ((r (var-get revision)))
    (var-set revision (+ r u1))
    (ok (+ r u1))))

(define-private (bounded (id (string-utf8 64))) (<= (len id) MAX-ID-LEN))

(define-private (sqr (x int)) (* x x))

(define-private (mul-scaled (x int) (y int)) (/ (* x y) (to-int SCALE)))

(define-private (sum-squares (x int) (acc int)) (+ acc (sqr x)))

(define-private (calc-norm (v (list 64 int)))
  (let ((acc (fold sum-squares v 0)))
    ;; sqrt not available; keep squared norm scaled
    acc))

(define-private (validate-vec (v (list 64 int)) (dim uint))
  (and (> dim u0)
       (<= dim u64)
       (is-eq (len v) dim)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; public
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-admin (new-admin principal))
  (begin (asserts! (only-admin) ERR-NOT-AUTHORIZED) (var-set admin new-admin) (ok new-admin)))

(define-public (link (a-kind (string-utf8 16)) (a-id (string-utf8 64)) (b-kind (string-utf8 16)) (b-id (string-utf8 64)))
  (begin
    (asserts! (and (bounded a-id) (bounded b-id)) ERR-INPUT-BOUNDS)
    (let ((cur (default-to u0 (get count (map-get? links { a-kind: a-kind, a-id: a-id, b-kind: b-kind, b-id: b-id }))))
         )
      (map-set links { a-kind: a-kind, a-id: a-id, b-kind: b-kind, b-id: b-id } { count: (+ cur u1) })
      (ok (+ cur u1)))))

(define-public (upsert-embedding (kind (string-utf8 16)) (id (string-utf8 64)) (vec (list 64 int)) (dim uint))
  (begin
    (asserts! (and (bounded id) (validate-vec vec dim)) ERR-INPUT-BOUNDS)
    (let ((n (calc-norm vec)) (rev (unwrap-panic (inc-rev))))
      (map-set embeddings { kind: kind, id: id } { vec: vec, dim: dim, norm: n, updated-by: tx-sender, rev: rev })
      (ok rev))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-only
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-admin) (var-get admin))
(define-read-only (get-revision) (var-get revision))

(define-read-only (get-embedding (kind (string-utf8 16)) (id (string-utf8 64)))
  (match (map-get? embeddings { kind: kind, id: id }) entry (ok entry) ERR-NOT-FOUND))

(define-read-only (get-link (a-kind (string-utf8 16)) (a-id (string-utf8 64)) (b-kind (string-utf8 16)) (b-id (string-utf8 64)))
  (default-to u0 (get count (map-get? links { a-kind: a-kind, a-id: a-id, b-kind: b-kind, b-id: b-id }))))

(define-read-only (get-norm (vec (list 64 int))) (calc-norm vec))

(define-read-only (has-embedding (kind (string-utf8 16)) (id (string-utf8 64)))
  (is-some (map-get? embeddings { kind: kind, id: id })))
