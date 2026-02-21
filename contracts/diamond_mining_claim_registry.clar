;; title: diamond_mining_claim_registry
;; version: 1.0.0
;; summary: Smart contract for Diamond Mining Claim Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-CLAIM u400)
(define-constant ERR-CLAIM-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-claims uint u0)
(define-data-var claim-counter uint u0)

(define-map claims
  { claim-id: uint }
  {
    miner: principal,
    location: (string-ascii 100),
    carat-weight: uint,
    claim-status: (string-ascii 20),
    registered-at: uint,
    verified-at: (optional uint),
    verified-by: (optional principal)
  }
)

(define-map miner-claims
  { miner: principal }
  { claim-ids: (list 100 uint) }
)

(define-map claim-disputes
  { claim-id: uint }
  {
    disputer: principal,
    reason: (string-ascii 200),
    filed-at: uint,
    resolved: bool
  }
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-miner-claims (miner principal))
  (map-get? miner-claims { miner: miner })
)

(define-read-only (get-total-claims)
  (ok (var-get total-claims))
)

(define-public (register-claim (location (string-ascii 100)) (carat-weight uint))
  (let
    (
      (claim-id (+ (var-get claim-counter) u1))
    )
    (if (> carat-weight u0)
      (begin
        (map-set claims
          { claim-id: claim-id }
          {
            miner: tx-sender,
            location: location,
            carat-weight: carat-weight,
            claim-status: "pending",
            registered-at: burn-block-height,
            verified-at: none,
            verified-by: none
          }
        )
        (var-set claim-counter claim-id)
        (var-set total-claims (+ (var-get total-claims) u1))
        (ok claim-id)
      )
      (err ERR-INVALID-CLAIM)
    )
  )
)

(define-public (verify-claim (claim-id uint))
  (let
    (
      (claim (map-get? claims { claim-id: claim-id }))
    )
    (if (is-some claim)
      (let
        (
          (claim-data (unwrap! claim (err ERR-NOT-FOUND)))
        )
        (if (is-eq (get claim-status claim-data) "pending")
          (begin
            (map-set claims
              { claim-id: claim-id }
              (merge claim-data {
                claim-status: "verified",
                verified-at: (some burn-block-height),
                verified-by: (some tx-sender)
              })
            )
            (ok true)
          )
          (err ERR-INVALID-CLAIM)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (file-dispute (claim-id uint) (reason (string-ascii 200)))
  (let
    (
      (claim (map-get? claims { claim-id: claim-id }))
    )
    (if (is-some claim)
      (begin
        (map-set claim-disputes
          { claim-id: claim-id }
          {
            disputer: tx-sender,
            reason: reason,
            filed-at: burn-block-height,
            resolved: false
          }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (resolve-dispute (claim-id uint) (approved bool))
  (let
    (
      (dispute (map-get? claim-disputes { claim-id: claim-id }))
    )
    (if (is-some dispute)
      (begin
        (map-set claim-disputes
          { claim-id: claim-id }
          (merge (unwrap! dispute (err ERR-NOT-FOUND)) {
            resolved: true
          })
        )
        (if approved
          (ok true)
          (err ERR-INVALID-CLAIM)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-claim (claim-id uint))
  (let
    (
      (claim (map-get? claims { claim-id: claim-id }))
    )
    (if (is-some claim)
      (let
        (
          (claim-data (unwrap! claim (err ERR-NOT-FOUND)))
        )
        (if (is-eq (get miner claim-data) tx-sender)
          (begin
            (map-set claims
              { claim-id: claim-id }
              (merge claim-data {
                claim-status: "revoked"
              })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)
