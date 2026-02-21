;; title: ski_resort_pass_registry
;; version: 1.0.0
;; summary: Smart contract for Ski Resort Pass Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u1)
(define-constant ERR-NOT-FOUND u2)
(define-constant ERR-ALREADY-EXISTS u3)
(define-constant ERR-INVALID-PASS-TYPE u4)
(define-constant ERR-PASS-EXPIRED u5)

(define-data-var total-passes uint u0)
(define-data-var pass-counter uint u0)

(define-map passes
  { pass-id: uint }
  {
    owner: principal,
    pass-type: (string-ascii 20),
    created-at: uint,
    expires-at: uint,
    days-valid: uint,
    active: bool
  }
)

(define-map pass-holders
  { holder: principal }
  { passes-owned: (list 100 uint) }
)

(define-map resorts
  { resort-name: (string-ascii 50) }
  { manager: principal, created-at: uint }
)

(define-read-only (get-pass (pass-id uint))
  (map-get? passes { pass-id: pass-id })
)

(define-read-only (get-holder-passes (holder principal))
  (map-get? pass-holders { holder: holder })
)

(define-read-only (is-pass-valid (pass-id uint))
  (let ((pass (map-get? passes { pass-id: pass-id })))
    (if (is-none pass)
      (err ERR-NOT-FOUND)
      (let ((pass-data (unwrap! pass (err ERR-NOT-FOUND))))
        (if (and (get active pass-data) (< burn-block-height (get expires-at pass-data)))
          (ok true)
          (err ERR-PASS-EXPIRED)
        )
      )
    )
  )
)

(define-public (register-resort (resort-name (string-ascii 50)))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (let ((existing (map-get? resorts { resort-name: resort-name })))
      (if (is-some existing)
        (err ERR-ALREADY-EXISTS)
        (begin
          (map-set resorts { resort-name: resort-name } { manager: tx-sender, created-at: burn-block-height })
          (ok true)
        )
      )
    )
  )
)

(define-public (issue-pass (owner principal) (pass-type (string-ascii 20)) (days-valid uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (begin
      (var-set pass-counter (+ (var-get pass-counter) u1))
      (let ((new-pass-id (var-get pass-counter)))
        (map-set passes
          { pass-id: new-pass-id }
          {
            owner: owner,
            pass-type: pass-type,
            created-at: burn-block-height,
            expires-at: (+ burn-block-height (* days-valid u144)),
            days-valid: days-valid,
            active: true
          }
        )
        (var-set total-passes (+ (var-get total-passes) u1))
        (let ((holder-data (map-get? pass-holders { holder: owner })))
          (if (is-some holder-data)
            (let ((current-passes (get passes-owned (unwrap! holder-data (err ERR-NOT-FOUND)))))
              (map-set pass-holders { holder: owner } { passes-owned: (unwrap! (as-max-len? (concat current-passes (list new-pass-id)) u100) (err u6)) })
            )
            (map-set pass-holders { holder: owner } { passes-owned: (list new-pass-id) })
          )
        )
        (ok new-pass-id)
      )
    )
  )
)

(define-public (revoke-pass (pass-id uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (let ((pass (map-get? passes { pass-id: pass-id })))
      (if (is-none pass)
        (err ERR-NOT-FOUND)
        (begin
          (map-set passes { pass-id: pass-id } (merge (unwrap! pass (err ERR-NOT-FOUND)) { active: false }))
          (ok true)
        )
      )
    )
  )
)

(define-public (renew-pass (pass-id uint) (additional-days uint))
  (let ((pass (map-get? passes { pass-id: pass-id })))
    (if (is-none pass)
      (err ERR-NOT-FOUND)
      (let ((pass-data (unwrap! pass (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get owner pass-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set passes { pass-id: pass-id } (merge pass-data { expires-at: (+ (get expires-at pass-data) (* additional-days u144)), days-valid: (+ (get days-valid pass-data) additional-days) }))
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-total-passes)
  (ok (var-get total-passes))
)
