;; title: landscaping_service_contract_registry
;; version: 1.0.0
;; summary: Smart contract for Landscaping Service Contract Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-CONTRACT-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-constant CONTRACT-ACTIVE u1)
(define-constant CONTRACT-COMPLETED u2)
(define-constant CONTRACT-CANCELLED u3)

(define-map landscaping-contracts
  { contract-id: uint }
  {
    client: principal,
    contractor: principal,
    property-address: (string-ascii 100),
    service-type: (string-ascii 50),
    start-date: uint,
    end-date: uint,
    total-cost: uint,
    status: uint,
    created-at: uint
  }
)

(define-map contract-counter
  { key: (string-ascii 1) }
  { value: uint }
)

(define-data-var next-contract-id uint u1)

(define-read-only (get-contract (contract-id uint))
  (map-get? landscaping-contracts { contract-id: contract-id })
)

(define-read-only (get-contract-status (contract-id uint))
  (let ((contract (map-get? landscaping-contracts { contract-id: contract-id })))
    (match contract
      c (ok (get status c))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-next-contract-id)
  (var-get next-contract-id)
)

(define-public (register-contract
  (client principal)
  (contractor principal)
  (property-address (string-ascii 100))
  (service-type (string-ascii 50))
  (duration-days uint)
  (total-cost uint)
)
  (let (
    (contract-id (var-get next-contract-id))
    (start-block burn-block-height)
    (end-block (+ start-block (* duration-days u144)))
  )
    (if (> total-cost u0)
      (begin
        (map-set landscaping-contracts
          { contract-id: contract-id }
          {
            client: client,
            contractor: contractor,
            property-address: property-address,
            service-type: service-type,
            start-date: start-block,
            end-date: end-block,
            total-cost: total-cost,
            status: CONTRACT-ACTIVE,
            created-at: burn-block-height
          }
        )
        (var-set next-contract-id (+ contract-id u1))
        (ok contract-id)
      )
      (err ERR-INSUFFICIENT-BALANCE)
    )
  )
)

(define-public (update-contract-status
  (contract-id uint)
  (new-status uint)
  (caller principal)
)
  (let ((contract (map-get? landscaping-contracts { contract-id: contract-id })))
    (match contract
      c (if (or (is-eq caller (get contractor c)) (is-eq caller (get client c)))
          (if (and (>= new-status CONTRACT-ACTIVE) (<= new-status CONTRACT-CANCELLED))
            (begin
              (map-set landscaping-contracts
                { contract-id: contract-id }
                (merge c { status: new-status })
              )
              (ok true)
            )
            (err ERR-INVALID-STATUS)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-contract (contract-id uint) (caller principal))
  (let ((contract (map-get? landscaping-contracts { contract-id: contract-id })))
    (match contract
      c (if (is-eq caller (get contractor c))
          (begin
            (map-set landscaping-contracts
              { contract-id: contract-id }
              (merge c { status: CONTRACT-COMPLETED })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-contract (contract-id uint) (caller principal))
  (let ((contract (map-get? landscaping-contracts { contract-id: contract-id })))
    (match contract
      c (if (or (is-eq caller (get client c)) (is-eq caller (get contractor c)))
          (begin
            (map-set landscaping-contracts
              { contract-id: contract-id }
              (merge c { status: CONTRACT-CANCELLED })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
