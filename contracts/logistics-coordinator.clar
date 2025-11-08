;; logistics-coordinator
;; Shipping, delivery, and logistics management

(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u1301))
(define-constant err-unauthorized (err u1302))

(define-data-var shipment-nonce uint u0)
(define-data-var exchange-nonce uint u0)

(define-map shipments
    { shipment-id: uint }
    { rental-id: uint, tracking-number: (string-ascii 100), from-address: (string-ascii 200), to-address: (string-ascii 200), shipped-at: uint, delivered-at: (optional uint) }
)

(define-map returns
    { return-id: uint }
    { rental-id: uint, return-label: (string-ascii 100), returned-at: (optional uint), received-at: (optional uint) }
)

(define-map campus-delivery
    { rental-id: uint }
    { campus-location: (string-ascii 100), pickup-ready: bool, picked-up: bool }
)

(define-map digital-access
    { textbook-id: uint, student: principal }
    { access-code: (string-ascii 100), expiry-date: uint, active: bool }
)

(define-map damage-disputes
    { dispute-id: uint }
    { rental-id: uint, reported-by: principal, damage-description: (string-ascii 500), photos-hash: (string-ascii 64), resolved: bool }
)

(define-map campus-exchanges
    { exchange-id: uint }
    { textbook-id: uint, from-student: principal, to-student: principal, campus: (string-ascii 100), completed: bool }
)

(define-read-only (get-shipment (shipment-id uint))
    (map-get? shipments { shipment-id: shipment-id })
)

(define-public (create-shipment (rental-id uint) (tracking-number (string-ascii 100)) (from-address (string-ascii 200)) (to-address (string-ascii 200)))
    (let ((shipment-id (var-get shipment-nonce)))
        (map-set shipments { shipment-id: shipment-id }
            { rental-id: rental-id, tracking-number: tracking-number, from-address: from-address, to-address: to-address, shipped-at: stacks-block-height, delivered-at: none })
        (var-set shipment-nonce (+ shipment-id u1))
        (ok shipment-id)
    )
)

(define-public (mark-delivered (shipment-id uint))
    (let ((shipment (unwrap! (get-shipment shipment-id) err-not-found)))
        (map-set shipments { shipment-id: shipment-id }
            (merge shipment { delivered-at: (some stacks-block-height) }))
        (ok true)
    )
)

(define-public (create-return-label (rental-id uint) (return-label (string-ascii 100)))
    (let ((return-id (var-get shipment-nonce)))
        (map-set returns { return-id: return-id }
            { rental-id: rental-id, return-label: return-label, returned-at: none, received-at: none })
        (ok return-id)
    )
)

(define-public (setup-campus-delivery (rental-id uint) (campus-location (string-ascii 100)))
    (begin
        (map-set campus-delivery { rental-id: rental-id }
            { campus-location: campus-location, pickup-ready: false, picked-up: false })
        (ok true)
    )
)

(define-public (mark-pickup-ready (rental-id uint))
    (let ((delivery (unwrap! (map-get? campus-delivery { rental-id: rental-id }) err-not-found)))
        (map-set campus-delivery { rental-id: rental-id }
            (merge delivery { pickup-ready: true }))
        (ok true)
    )
)

(define-public (grant-digital-access (textbook-id uint) (student principal) (access-code (string-ascii 100)) (expiry-date uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (map-set digital-access { textbook-id: textbook-id, student: student }
            { access-code: access-code, expiry-date: expiry-date, active: true })
        (ok true)
    )
)

(define-public (report-damage (rental-id uint) (damage-description (string-ascii 500)) (photos-hash (string-ascii 64)))
    (let ((dispute-id (var-get shipment-nonce)))
        (map-set damage-disputes { dispute-id: dispute-id }
            { rental-id: rental-id, reported-by: tx-sender, damage-description: damage-description, photos-hash: photos-hash, resolved: false })
        (ok dispute-id)
    )
)

(define-public (create-campus-exchange (textbook-id uint) (to-student principal) (campus (string-ascii 100)))
    (let ((exchange-id (var-get exchange-nonce)))
        (map-set campus-exchanges { exchange-id: exchange-id }
            { textbook-id: textbook-id, from-student: tx-sender, to-student: to-student, campus: campus, completed: false })
        (var-set exchange-nonce (+ exchange-id u1))
        (ok exchange-id)
    )
)

(define-public (complete-exchange (exchange-id uint))
    (let ((exchange (unwrap! (map-get? campus-exchanges { exchange-id: exchange-id }) err-not-found)))
        (asserts! (or (is-eq tx-sender (get from-student exchange)) (is-eq tx-sender (get to-student exchange))) err-unauthorized)
        (map-set campus-exchanges { exchange-id: exchange-id }
            (merge exchange { completed: true }))
        (ok true)
    )
)
