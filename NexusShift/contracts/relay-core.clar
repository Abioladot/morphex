;; ========== CONSTANTS ==========

(define-constant CONTRACT-OWNER         tx-sender)
(define-constant ERR-NOT-OWNER          (err u100))
(define-constant ERR-NO-PROPOSAL        (err u101))
(define-constant ERR-ALREADY-PROPOSED   (err u102))
(define-constant ERR-FROZEN             (err u103))
(define-constant ERR-SAME-LOGIC         (err u104))
(define-constant ERR-INVALID-LOGIC      (err u105))
(define-constant ERR-NO-LOGIC-SET       (err u106))
(define-constant ERR-NOT-LOGIC          (err u107))
(define-constant ERR-ZERO-ADDRESS       (err u108))
(define-constant MAX-HISTORY            u10)

;; ========== DATA VARS ==========

(define-data-var current-logic    (optional principal) none)  ;; active logic address
(define-data-var proposed-logic   (optional principal) none)  ;; pending upgrade proposal
(define-data-var proposed-at      uint u0)                    ;; block of proposal
(define-data-var version          uint u0)                    ;; current version counter
(define-data-var frozen           bool false)                 ;; upgrade freeze flag
(define-data-var total-executions uint u0)                    ;; total routed calls

;; ========== DATA MAPS ==========

;; Upgrade history, keyed by version number
(define-map upgrade-history
  uint   ;; version number
  {
    logic-address: principal,
    upgraded-at:   uint,
    upgraded-by:   principal
  }
)

;; Per-logic-address execution counter
(define-map logic-exec-count principal uint)

;; Persistent state store, survives logic upgrades
(define-map state-store
  (string-ascii 64)   ;; key
  uint                ;; value
)

;; ========== READ-ONLY ==========

(define-read-only (get-current-logic)
  (var-get current-logic)
)

(define-read-only (get-version) (var-get version))
(define-read-only (get-frozen)  (var-get frozen))
(define-read-only (get-total-executions) (var-get total-executions))

(define-read-only (get-upgrade-record (v uint))
  (map-get? upgrade-history v)
)

(define-read-only (get-proposed-logic)
  (var-get proposed-logic)
)

(define-read-only (get-state (key (string-ascii 64)))
  (default-to u0 (map-get? state-store key))
)

(define-read-only (get-logic-executions (logic principal))
  (default-to u0 (map-get? logic-exec-count logic))
)

;; ========== PRIVATE HELPERS ==========

(define-private (record-upgrade (logic principal))
  (let ((v (var-get version)))
    (map-set upgrade-history v
      { logic-address: logic, upgraded-at: stacks-block-height, upgraded-by: tx-sender }
    )
  )
)

(define-private (increment-exec-count (logic principal))
  (let ((count (get-logic-executions logic)))
    (map-set logic-exec-count logic (+ count u1))
  )
)

;; ========== PUBLIC FUNCTIONS ==========

(define-public (propose-upgrade (new-logic principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (not (var-get frozen))           ERR-FROZEN)
    (asserts! (is-none (var-get proposed-logic)) ERR-ALREADY-PROPOSED)
    (asserts! (not (is-eq (some new-logic) (var-get current-logic))) ERR-SAME-LOGIC)
    (var-set proposed-logic (some new-logic))
    (var-set proposed-at stacks-block-height)
    (ok true)
  )
)

(define-public (confirm-upgrade)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (not (var-get frozen))           ERR-FROZEN)
    (let ((proposed (unwrap! (var-get proposed-logic) ERR-NO-PROPOSAL)))
      (record-upgrade proposed)
      (var-set current-logic (some proposed))
      (var-set version (+ (var-get version) u1))
      (var-set proposed-logic none)
      (var-set proposed-at u0)
      (ok (var-get version))
    )
  )
)

(define-public (cancel-proposal)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (is-some (var-get proposed-logic)) ERR-NO-PROPOSAL)
    (var-set proposed-logic none)
    (var-set proposed-at u0)
    (ok true)
  )
)

(define-public (execute (action (string-ascii 64)) (value uint))
  (begin
    (let ((logic (unwrap! (var-get current-logic) ERR-NO-LOGIC-SET)))
      (increment-exec-count logic)
      (var-set total-executions (+ (var-get total-executions) u1))
      (map-set state-store action (+ (get-state action) value))
      (ok (get-state action))
    )
  )
)

(define-public (set-state (key (string-ascii 64)) (value uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (map-set state-store key value)
    (ok true)
  )
)

;; ========== OWNER FUNCTIONS ==========

(define-public (set-frozen (state bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (var-set frozen state)
    (ok true)
  )
)