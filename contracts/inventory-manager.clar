;; inventory-manager
;; Textbook listings, rental matching, and condition tracking

(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u1201))
(define-constant err-unauthorized (err u1202))

(define-data-var textbook-nonce uint u0)
(define-data-var rental-nonce uint u0)
(define-data-var buyback-nonce uint u0)

(define-constant condition-new u0)
(define-constant condition-good u1)
(define-constant condition-fair u2)
(define-constant condition-poor u3)

(define-map textbooks
    { textbook-id: uint }
    { owner: principal, isbn: (string-ascii 20), title: (string-ascii 200), edition: uint, condition: uint, rental-price: uint, available: bool, campus: (string-ascii 100) }
)

(define-map rentals
    { rental-id: uint }
    { textbook-id: uint, renter: principal, semester: (string-ascii 20), start-date: uint, due-date: uint, returned: bool, late-fee: uint }
)

(define-map buyback-offers
    { buyback-id: uint }
    { textbook-id: uint, offer-amount: uint, accepted: bool, offered-by: principal }
)

(define-map syllabus-requirements
    { course-id: (string-ascii 50), semester: (string-ascii 20) }
    { required-isbns: (list 10 (string-ascii 20)), professor: (string-ascii 100) }
)

(define-map peer-rentals
    { rental-id: uint }
    { from-student: principal, to-student: principal, textbook-id: uint, agreed-price: uint, active: bool }
)

(define-read-only (get-textbook (textbook-id uint))
    (map-get? textbooks { textbook-id: textbook-id })
)

(define-read-only (get-rental (rental-id uint))
    (map-get? rentals { rental-id: rental-id })
)

(define-public (list-textbook (isbn (string-ascii 20)) (title (string-ascii 200)) (edition uint) (condition uint) (rental-price uint) (campus (string-ascii 100)))
    (let ((textbook-id (var-get textbook-nonce)))
        (asserts! (<= condition u3) err-unauthorized)
        (map-set textbooks { textbook-id: textbook-id }
            { owner: tx-sender, isbn: isbn, title: title, edition: edition, condition: condition, rental-price: rental-price, available: true, campus: campus })
        (var-set textbook-nonce (+ textbook-id u1))
        (ok textbook-id)
    )
)

(define-public (rent-textbook (textbook-id uint) (semester (string-ascii 20)) (due-date uint))
    (let ((textbook (unwrap! (get-textbook textbook-id) err-not-found)) (rental-id (var-get rental-nonce)))
        (asserts! (get available textbook) err-unauthorized)
        (map-set rentals { rental-id: rental-id }
            { textbook-id: textbook-id, renter: tx-sender, semester: semester, start-date: stacks-block-height, due-date: due-date, returned: false, late-fee: u0 })
        (map-set textbooks { textbook-id: textbook-id } (merge textbook { available: false }))
        (var-set rental-nonce (+ rental-id u1))
        (ok rental-id)
    )
)

(define-public (return-textbook (rental-id uint) (condition-at-return uint))
    (let ((rental (unwrap! (get-rental rental-id) err-not-found)) (textbook (unwrap! (get-textbook (get textbook-id rental)) err-not-found)))
        (asserts! (is-eq tx-sender (get renter rental)) err-unauthorized)
        (map-set rentals { rental-id: rental-id }
            (merge rental { returned: true, late-fee: (if (> stacks-block-height (get due-date rental)) u100000 u0) }))
        (map-set textbooks { textbook-id: (get textbook-id rental) }
            (merge textbook { available: true, condition: condition-at-return }))
        (ok true)
    )
)

(define-public (offer-buyback (textbook-id uint) (offer-amount uint))
    (let ((buyback-id (var-get buyback-nonce)))
        (asserts! (is-some (get-textbook textbook-id)) err-not-found)
        (map-set buyback-offers { buyback-id: buyback-id }
            { textbook-id: textbook-id, offer-amount: offer-amount, accepted: false, offered-by: tx-sender })
        (var-set buyback-nonce (+ buyback-id u1))
        (ok buyback-id)
    )
)

(define-public (accept-buyback (buyback-id uint))
    (let ((buyback (unwrap! (map-get? buyback-offers { buyback-id: buyback-id }) err-not-found)) (textbook (unwrap! (get-textbook (get textbook-id buyback)) err-not-found)))
        (asserts! (is-eq tx-sender (get owner textbook)) err-unauthorized)
        (map-set buyback-offers { buyback-id: buyback-id } (merge buyback { accepted: true }))
        (map-set textbooks { textbook-id: (get textbook-id buyback) }
            (merge textbook { owner: (get offered-by buyback) }))
        (ok true)
    )
)

(define-public (add-syllabus (course-id (string-ascii 50)) (semester (string-ascii 20)) (required-isbns (list 10 (string-ascii 20))) (professor (string-ascii 100)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
        (map-set syllabus-requirements { course-id: course-id, semester: semester }
            { required-isbns: required-isbns, professor: professor })
        (ok true)
    )
)

(define-public (create-peer-rental (textbook-id uint) (to-student principal) (agreed-price uint))
    (let ((rental-id (var-get rental-nonce)) (textbook (unwrap! (get-textbook textbook-id) err-not-found)))
        (asserts! (is-eq tx-sender (get owner textbook)) err-unauthorized)
        (map-set peer-rentals { rental-id: rental-id }
            { from-student: tx-sender, to-student: to-student, textbook-id: textbook-id, agreed-price: agreed-price, active: true })
        (ok rental-id)
    )
)
