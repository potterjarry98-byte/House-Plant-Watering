;; Plant Care Request Management Contract

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-PARAMS (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))

(define-data-var request-counter uint u0)

(define-map care-requests
  { request-id: uint }
  {
    plant-owner: principal,
    caretaker: (optional principal),
    plant-type: (string-ascii 50),
    watering-frequency: uint,
    start-block: uint,
    end-block: uint,
    care-instructions: (string-ascii 500),
    status: (string-ascii 20),
    last-watered: (optional uint)
  }
)

(define-map check-ins
  { request-id: uint, check-in-id: uint }
  {
    caretaker: principal,
    block-height: uint,
    photo-hash: (string-ascii 64),
    notes: (string-ascii 200),
    watered: bool
  }
)

(define-map request-check-in-counter
  { request-id: uint }
  { counter: uint }
)

(define-public (create-care-request
  (plant-type (string-ascii 50))
  (watering-frequency uint)
  (duration-blocks uint)
  (care-instructions (string-ascii 500))
)
  (let
    (
      (request-id (+ (var-get request-counter) u1))
      (start-block stacks-block-height)
      (end-block (+ stacks-block-height duration-blocks))
    )
    (asserts! (> watering-frequency u0) ERR-INVALID-PARAMS)
    (asserts! (> duration-blocks u0) ERR-INVALID-PARAMS)
    (asserts! (> (len plant-type) u0) ERR-INVALID-PARAMS)

    (map-set care-requests
      { request-id: request-id }
      {
        plant-owner: tx-sender,
        caretaker: none,
        plant-type: plant-type,
        watering-frequency: watering-frequency,
        start-block: start-block,
        end-block: end-block,
        care-instructions: care-instructions,
        status: "open",
        last-watered: none
      }
    )

    (map-set request-check-in-counter
      { request-id: request-id }
      { counter: u0 }
    )

    (var-set request-counter request-id)
    (ok request-id)
  )
)

(define-public (accept-care-request (request-id uint))
  (let
    (
      (request (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get status request) "open") ERR-INVALID-PARAMS)
    (asserts! (not (is-eq tx-sender (get plant-owner request))) ERR-UNAUTHORIZED)

    (map-set care-requests
      { request-id: request-id }
      (merge request {
        caretaker: (some tx-sender),
        status: "assigned"
      })
    )
    (ok true)
  )
)

(define-public (submit-check-in
  (request-id uint)
  (photo-hash (string-ascii 64))
  (notes (string-ascii 200))
  (watered bool)
)
  (let
    (
      (request (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND))
      (counter-data (unwrap! (map-get? request-check-in-counter { request-id: request-id }) ERR-NOT-FOUND))
      (check-in-id (+ (get counter counter-data) u1))
      (current-caretaker (unwrap! (get caretaker request) ERR-UNAUTHORIZED))
    )
    (asserts! (is-eq tx-sender current-caretaker) ERR-UNAUTHORIZED)
    (asserts! (>= stacks-block-height (get start-block request)) ERR-INVALID-PARAMS)
    (asserts! (<= stacks-block-height (get end-block request)) ERR-INVALID-PARAMS)

    (map-set check-ins
      { request-id: request-id, check-in-id: check-in-id }
      {
        caretaker: tx-sender,
        block-height: stacks-block-height,
        photo-hash: photo-hash,
        notes: notes,
        watered: watered
      }
    )

    (map-set request-check-in-counter
      { request-id: request-id }
      { counter: check-in-id }
    )

    (if watered
      (map-set care-requests
        { request-id: request-id }
        (merge request { last-watered: (some stacks-block-height) })
      )
      true
    )

    (ok check-in-id)
  )
)

(define-public (complete-care-request (request-id uint))
  (let
    (
      (request (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get plant-owner request)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status request) "assigned") ERR-INVALID-PARAMS)

    (map-set care-requests
      { request-id: request-id }
      (merge request { status: "completed" })
    )
    (ok true)
  )
)

(define-read-only (get-care-request (request-id uint))
  (map-get? care-requests { request-id: request-id })
)

(define-read-only (get-check-in (request-id uint) (check-in-id uint))
  (map-get? check-ins { request-id: request-id, check-in-id: check-in-id })
)

(define-read-only (get-request-counter)
  (var-get request-counter)
)

(define-read-only (needs-watering (request-id uint))
  (match (map-get? care-requests { request-id: request-id })
    request
      (let
        (
          (frequency (get watering-frequency request))
          (last-watered (get last-watered request))
        )
        (match last-watered
          last-block (>= (- stacks-block-height last-block) frequency)
          true
        )
      )
    false
  )
)
