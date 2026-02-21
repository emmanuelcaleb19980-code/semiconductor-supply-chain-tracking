;; title: semiconductor_supply_chain_tracking
;; version: 1.0.0
;; summary: Smart contract for Semiconductor Supply Chain Tracking

;; Error codes
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-STATUS (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-LOCATION (err u402))
(define-constant ERR-SHIPMENT-LOCKED (err u403))

;; Data structures
(define-map shipments
  { shipment-id: (string-ascii 64) }
  {
    product-code: (string-ascii 64),
    origin-facility: (string-ascii 128),
    destination-facility: (string-ascii 128),
    current-location: (string-ascii 128),
    status: (string-ascii 32),
    quantity: uint,
    created-block: uint,
    last-updated-block: uint,
    owner: principal
  }
)

(define-map shipment-history
  { shipment-id: (string-ascii 64), event-index: uint }
  {
    location: (string-ascii 128),
    status: (string-ascii 32),
    timestamp: uint,
    recorded-by: principal,
    temperature: int,
    humidity: int,
    notes: (string-ascii 256)
  }
)

(define-map shipment-event-count
  { shipment-id: (string-ascii 64) }
  { count: uint }
)

(define-map facilities
  { facility-id: (string-ascii 64) }
  {
    facility-name: (string-ascii 128),
    facility-type: (string-ascii 32),
    latitude: int,
    longitude: int,
    authorized-operators: (list 10 principal)
  }
)

(define-map product-batches
  { batch-id: (string-ascii 64) }
  {
    product-code: (string-ascii 64),
    manufacturing-date: uint,
    quantity: uint,
    current-shipment: (optional (string-ascii 64)),
    batch-status: (string-ascii 32)
  }
)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-shipment-id uint u1000)

;; Public function: Register a new shipment
(define-public (register-shipment 
  (shipment-id (string-ascii 64))
  (product-code (string-ascii 64))
  (origin-facility (string-ascii 128))
  (destination-facility (string-ascii 128))
  (quantity uint)
)
  (let ((caller tx-sender))
    (if (map-insert shipments
      { shipment-id: shipment-id }
      {
        product-code: product-code,
        origin-facility: origin-facility,
        destination-facility: destination-facility,
        current-location: origin-facility,
        status: "registered",
        quantity: quantity,
        created-block: burn-block-height,
        last-updated-block: burn-block-height,
        owner: caller
      }
    )
      (begin
        (map-insert shipment-event-count { shipment-id: shipment-id } { count: u0 })
        (ok shipment-id)
      )
      ERR-ALREADY-EXISTS
    )
  )
)

;; Public function: Update shipment location and status
(define-public (update-shipment-location
  (shipment-id (string-ascii 64))
  (new-location (string-ascii 128))
  (new-status (string-ascii 32))
  (temperature int)
  (humidity int)
  (notes (string-ascii 256))
)
  (let (
    (shipment (map-get? shipments { shipment-id: shipment-id }))
    (caller tx-sender)
    (event-count (default-to { count: u0 } (map-get? shipment-event-count { shipment-id: shipment-id })))
  )
    (match shipment
      shipment-data (begin
        (asserts! (is-eq (get owner shipment-data) caller) ERR-UNAUTHORIZED)
        (map-set shipments
          { shipment-id: shipment-id }
          (merge shipment-data {
            current-location: new-location,
            status: new-status,
            last-updated-block: burn-block-height
          })
        )
        (map-insert shipment-history
          { shipment-id: shipment-id, event-index: (get count event-count) }
          {
            location: new-location,
            status: new-status,
            timestamp: burn-block-height,
            recorded-by: caller,
            temperature: temperature,
            humidity: humidity,
            notes: notes
          }
        )
        (map-set shipment-event-count
          { shipment-id: shipment-id }
          { count: (+ (get count event-count) u1) }
        )
        (ok { location: new-location, status: new-status })
      )
      ERR-NOT-FOUND
    )
  )
)

;; Public function: Register a new facility
(define-public (register-facility
  (facility-id (string-ascii 64))
  (facility-name (string-ascii 128))
  (facility-type (string-ascii 32))
  (latitude int)
  (longitude int)
)
  (let ((caller tx-sender))
    (asserts! (is-eq caller (var-get contract-owner)) ERR-UNAUTHORIZED)
    (if (map-insert facilities
      { facility-id: facility-id }
      {
        facility-name: facility-name,
        facility-type: facility-type,
        latitude: latitude,
        longitude: longitude,
        authorized-operators: (list caller)
      }
    )
      (ok facility-id)
      ERR-ALREADY-EXISTS
    )
  )
)

;; Public function: Register product batch
(define-public (register-product-batch
  (batch-id (string-ascii 64))
  (product-code (string-ascii 64))
  (quantity uint)
)
  (if (map-insert product-batches
    { batch-id: batch-id }
    {
      product-code: product-code,
      manufacturing-date: burn-block-height,
      quantity: quantity,
      current-shipment: none,
      batch-status: "active"
    }
  )
    (ok batch-id)
    ERR-ALREADY-EXISTS
  )
)

;; Public function: Assign batch to shipment
(define-public (assign-batch-to-shipment
  (batch-id (string-ascii 64))
  (shipment-id (string-ascii 64))
)
  (let (
    (batch (map-get? product-batches { batch-id: batch-id }))
    (shipment (map-get? shipments { shipment-id: shipment-id }))
    (caller tx-sender)
  )
    (match batch
      batch-data (begin
        (asserts! (is-eq (get batch-status batch-data) "active") ERR-INVALID-STATUS)
        (match shipment
          shipment-data (begin
            (asserts! (is-eq (get owner shipment-data) caller) ERR-UNAUTHORIZED)
            (map-set product-batches
              { batch-id: batch-id }
              (merge batch-data { current-shipment: (some shipment-id) })
            )
            (ok { batch-id: batch-id, shipment-id: shipment-id })
          )
          ERR-NOT-FOUND
        )
      )
      ERR-NOT-FOUND
    )
  )
)

;; Read-only function: Get shipment details
(define-read-only (get-shipment (shipment-id (string-ascii 64)))
  (map-get? shipments { shipment-id: shipment-id })
)

;; Read-only function: Get shipment history event
(define-read-only (get-shipment-event (shipment-id (string-ascii 64)) (event-index uint))
  (map-get? shipment-history { shipment-id: shipment-id, event-index: event-index })
)

;; Read-only function: Get shipment event count
(define-read-only (get-shipment-event-count (shipment-id (string-ascii 64)))
  (default-to { count: u0 } (map-get? shipment-event-count { shipment-id: shipment-id }))
)

;; Read-only function: Get facility details
(define-read-only (get-facility (facility-id (string-ascii 64)))
  (map-get? facilities { facility-id: facility-id })
)

;; Read-only function: Get product batch details
(define-read-only (get-product-batch (batch-id (string-ascii 64)))
  (map-get? product-batches { batch-id: batch-id })
)

;; Read-only function: Get contract owner
(define-read-only (get-contract-owner)
  (var-get contract-owner)
)
