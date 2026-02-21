;; title: gemstone_appraisal_registry
;; version: 1.0.0
;; summary: Smart contract for Gemstone Appraisal Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-APPRAISAL u400)
(define-constant ERR-DUPLICATE-ENTRY u409)

(define-data-var next-appraisal-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map gemstones
  { id: uint }
  {
    name: (string-ascii 50),
    carat-weight: uint,
    color-grade: (string-ascii 10),
    clarity-grade: (string-ascii 10),
    appraiser: principal,
    appraisal-value: uint,
    created-at: uint,
    certificate-id: (string-ascii 30)
  }
)

(define-map appraiser-registry
  { address: principal }
  {
    name: (string-ascii 50),
    license-number: (string-ascii 20),
    registered-at: uint,
    total-appraisals: uint
  }
)

(define-map appraisal-history
  { gemstone-id: uint, timestamp: uint }
  {
    previous-value: uint,
    appraiser: principal
  }
)

(define-read-only (get-gemstone (id uint))
  (map-get? gemstones { id: id })
)

(define-read-only (get-appraiser-info (appraiser principal))
  (map-get? appraiser-registry { address: appraiser })
)

(define-read-only (get-next-appraisal-id)
  (var-get next-appraisal-id)
)

(define-public (register-appraiser (name (string-ascii 50)) (license-number (string-ascii 20)))
  (let ((caller tx-sender))
    (if (is-some (map-get? appraiser-registry { address: caller }))
      (err ERR-DUPLICATE-ENTRY)
      (begin
        (map-set appraiser-registry
          { address: caller }
          {
            name: name,
            license-number: license-number,
            registered-at: burn-block-height,
            total-appraisals: u0
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (submit-appraisal
  (name (string-ascii 50))
  (carat-weight uint)
  (color-grade (string-ascii 10))
  (clarity-grade (string-ascii 10))
  (appraisal-value uint)
  (certificate-id (string-ascii 30))
)
  (let ((appraiser tx-sender) (appraisal-id (var-get next-appraisal-id)))
    (if (is-none (map-get? appraiser-registry { address: appraiser }))
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set gemstones
          { id: appraisal-id }
          {
            name: name,
            carat-weight: carat-weight,
            color-grade: color-grade,
            clarity-grade: clarity-grade,
            appraiser: appraiser,
            appraisal-value: appraisal-value,
            created-at: burn-block-height,
            certificate-id: certificate-id
          }
        )
        (var-set next-appraisal-id (+ appraisal-id u1))
        (ok appraisal-id)
      )
    )
  )
)

(define-public (update-appraisal-value (id uint) (new-value uint))
  (let ((gemstone (map-get? gemstones { id: id })) (caller tx-sender))
    (if (is-none gemstone)
      (err ERR-NOT-FOUND)
      (let ((gem (unwrap-panic gemstone)))
        (if (not (is-eq (get appraiser gem) caller))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set appraisal-history
              { gemstone-id: id, timestamp: burn-block-height }
              { previous-value: (get appraisal-value gem), appraiser: caller }
            )
            (map-set gemstones
              { id: id }
              (merge gem { appraisal-value: new-value })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (revoke-appraiser (target principal))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (begin
      (map-delete appraiser-registry { address: target })
      (ok true)
    )
  )
)
