;; ===================================================================
;; BIKE MAINTENANCE TRACKER - MAIN CONTRACT
;; ===================================================================
;; A comprehensive bicycle care logging system with service reminders,
;; parts replacement tracking, and shop recommendations.
;; ===================================================================

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-BIKE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-DATA (err u102))
(define-constant ERR-MAINTENANCE-NOT-FOUND (err u103))
(define-constant ERR-PART-NOT-FOUND (err u104))
(define-constant ERR-SHOP-NOT-FOUND (err u105))

;; Data Variables
(define-data-var next-bike-id uint u1)
(define-data-var next-maintenance-id uint u1)
(define-data-var next-part-id uint u1)
(define-data-var next-shop-id uint u1)

;; Data Maps
;; Bike registry
(define-map bikes
  { bike-id: uint }
  {
    owner: principal,
    brand: (string-ascii 50),
    model: (string-ascii 50),
    year: uint,
    bike-type: (string-ascii 20), ;; road, mountain, hybrid, etc.
    purchase-date: uint,
    odometer: uint, ;; in kilometers
    created-at: uint,
    is-active: bool
  }
)

;; Maintenance records
(define-map maintenance-records
  { maintenance-id: uint }
  {
    bike-id: uint,
    service-type: (string-ascii 50), ;; tune-up, brake-adjustment, etc.
    description: (string-ascii 500),
    cost: uint, ;; in micro-STX
    shop-id: (optional uint),
    odometer-at-service: uint,
    service-date: uint,
    next-service-due: uint,
    performed-by: (string-ascii 100), ;; shop name or "self"
    created-at: uint
  }
)

;; Parts replacement tracking
(define-map parts-replacements
  { part-id: uint }
  {
    bike-id: uint,
    part-name: (string-ascii 100),
    brand: (string-ascii 50),
    model: (string-ascii 50),
    cost: uint,
    installation-date: uint,
    expected-lifespan: uint, ;; in kilometers
    odometer-at-installation: uint,
    shop-id: (optional uint),
    warranty-months: uint,
    notes: (string-ascii 300),
    created-at: uint
  }
)

;; Bike shop registry
(define-map bike-shops
  { shop-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    phone: (string-ascii 20),
    rating: uint, ;; 1-5 scale
    specialty: (string-ascii 100),
    website: (optional (string-ascii 200)),
    created-by: principal,
    created-at: uint,
    is-verified: bool
  }
)

;; User bike ownership mapping
(define-map user-bikes
  { owner: principal, bike-id: uint }
  { is-owner: bool }
)

;; Service reminders
(define-map service-reminders
  { bike-id: uint, reminder-type: (string-ascii 50) }
  {
    last-service-block: uint,
    interval-blocks: uint, ;; blocks between services
    next-reminder-block: uint,
    is-active: bool
  }
)

;; Read-only functions
(define-read-only (get-bike-details (bike-id uint))
  (map-get? bikes { bike-id: bike-id })
)

(define-read-only (get-maintenance-record (maintenance-id uint))
  (map-get? maintenance-records { maintenance-id: maintenance-id })
)

(define-read-only (get-part-replacement (part-id uint))
  (map-get? parts-replacements { part-id: part-id })
)

(define-read-only (get-shop-details (shop-id uint))
  (map-get? bike-shops { shop-id: shop-id })
)

(define-read-only (is-bike-owner (owner principal) (bike-id uint))
  (default-to false
    (get is-owner (map-get? user-bikes { owner: owner, bike-id: bike-id }))
  )
)

(define-read-only (get-service-reminder (bike-id uint) (reminder-type (string-ascii 50)))
  (map-get? service-reminders { bike-id: bike-id, reminder-type: reminder-type })
)

(define-read-only (is-service-due (bike-id uint) (reminder-type (string-ascii 50)))
  (let ((reminder (get-service-reminder bike-id reminder-type)))
    (match reminder
      reminder-data
        (>= stacks-block-height (get next-reminder-block reminder-data))
      false
    )
  )
)

(define-read-only (get-next-bike-id)
  (var-get next-bike-id)
)

;; Public functions
(define-public (register-bike
  (brand (string-ascii 50))
  (model (string-ascii 50))
  (year uint)
  (bike-type (string-ascii 20))
  (purchase-date uint)
  (initial-odometer uint))

  (let ((bike-id (var-get next-bike-id)))
    (begin
      ;; Validate input
      (asserts! (> (len brand) u0) ERR-INVALID-DATA)
      (asserts! (> (len model) u0) ERR-INVALID-DATA)
      (asserts! (> year u1900) ERR-INVALID-DATA)
      (asserts! (> (len bike-type) u0) ERR-INVALID-DATA)

      ;; Create bike record
      (map-set bikes
        { bike-id: bike-id }
        {
          owner: tx-sender,
          brand: brand,
          model: model,
          year: year,
          bike-type: bike-type,
          purchase-date: purchase-date,
          odometer: initial-odometer,
          created-at: stacks-block-height,
          is-active: true
        }
      )

      ;; Set ownership
      (map-set user-bikes
        { owner: tx-sender, bike-id: bike-id }
        { is-owner: true }
      )

      ;; Increment bike ID counter
      (var-set next-bike-id (+ bike-id u1))

      (ok bike-id)
    )
  )
)

(define-public (log-maintenance
  (bike-id uint)
  (service-type (string-ascii 50))
  (description (string-ascii 500))
  (cost uint)
  (shop-id-opt (optional uint))
  (odometer-at-service uint)
  (service-date uint)
  (next-service-due uint)
  (performed-by (string-ascii 100)))

  (let ((maintenance-id (var-get next-maintenance-id)))
    (begin
      ;; Verify bike ownership
      (asserts! (is-bike-owner tx-sender bike-id) ERR-NOT-AUTHORIZED)

      ;; Validate input
      (asserts! (> (len service-type) u0) ERR-INVALID-DATA)
      (asserts! (> (len performed-by) u0) ERR-INVALID-DATA)
      (asserts! (<= service-date stacks-block-height) ERR-INVALID-DATA)

      ;; Create maintenance record
      (map-set maintenance-records
        { maintenance-id: maintenance-id }
        {
          bike-id: bike-id,
          service-type: service-type,
          description: description,
          cost: cost,
          shop-id: shop-id-opt,
          odometer-at-service: odometer-at-service,
          service-date: service-date,
          next-service-due: next-service-due,
          performed-by: performed-by,
          created-at: stacks-block-height
        }
      )

      ;; Update bike odometer if higher
      (match (get-bike-details bike-id)
        bike-data
          (if (> odometer-at-service (get odometer bike-data))
            (map-set bikes
              { bike-id: bike-id }
              (merge bike-data { odometer: odometer-at-service })
            )
            true
          )
        false
      )

      ;; Increment maintenance ID counter
      (var-set next-maintenance-id (+ maintenance-id u1))

      (ok maintenance-id)
    )
  )
)

(define-public (log-part-replacement
  (bike-id uint)
  (part-name (string-ascii 100))
  (brand (string-ascii 50))
  (model (string-ascii 50))
  (cost uint)
  (installation-date uint)
  (expected-lifespan uint)
  (odometer-at-installation uint)
  (shop-id-opt (optional uint))
  (warranty-months uint)
  (notes (string-ascii 300)))

  (let ((part-id (var-get next-part-id)))
    (begin
      ;; Verify bike ownership
      (asserts! (is-bike-owner tx-sender bike-id) ERR-NOT-AUTHORIZED)

      ;; Validate input
      (asserts! (> (len part-name) u0) ERR-INVALID-DATA)
      (asserts! (> (len brand) u0) ERR-INVALID-DATA)
      (asserts! (<= installation-date stacks-block-height) ERR-INVALID-DATA)

      ;; Create part replacement record
      (map-set parts-replacements
        { part-id: part-id }
        {
          bike-id: bike-id,
          part-name: part-name,
          brand: brand,
          model: model,
          cost: cost,
          installation-date: installation-date,
          expected-lifespan: expected-lifespan,
          odometer-at-installation: odometer-at-installation,
          shop-id: shop-id-opt,
          warranty-months: warranty-months,
          notes: notes,
          created-at: stacks-block-height
        }
      )

      ;; Update bike odometer if higher
      (match (get-bike-details bike-id)
        bike-data
          (if (> odometer-at-installation (get odometer bike-data))
            (map-set bikes
              { bike-id: bike-id }
              (merge bike-data { odometer: odometer-at-installation })
            )
            true
          )
        false
      )

      ;; Increment part ID counter
      (var-set next-part-id (+ part-id u1))

      (ok part-id)
    )
  )
)

(define-public (register-bike-shop
  (name (string-ascii 100))
  (location (string-ascii 200))
  (phone (string-ascii 20))
  (rating uint)
  (specialty (string-ascii 100))
  (website-opt (optional (string-ascii 200))))

  (let ((shop-id (var-get next-shop-id)))
    (begin
      ;; Validate input
      (asserts! (> (len name) u0) ERR-INVALID-DATA)
      (asserts! (> (len location) u0) ERR-INVALID-DATA)
      (asserts! (and (<= rating u5) (>= rating u1)) ERR-INVALID-DATA)

      ;; Create shop record
      (map-set bike-shops
        { shop-id: shop-id }
        {
          name: name,
          location: location,
          phone: phone,
          rating: rating,
          specialty: specialty,
          website: website-opt,
          created-by: tx-sender,
          created-at: stacks-block-height,
          is-verified: false
        }
      )

      ;; Increment shop ID counter
      (var-set next-shop-id (+ shop-id u1))

      (ok shop-id)
    )
  )
)

(define-public (set-service-reminder
  (bike-id uint)
  (reminder-type (string-ascii 50))
  (interval-blocks uint))

  (begin
    ;; Verify bike ownership
    (asserts! (is-bike-owner tx-sender bike-id) ERR-NOT-AUTHORIZED)

    ;; Validate input
    (asserts! (> (len reminder-type) u0) ERR-INVALID-DATA)
    (asserts! (> interval-blocks u0) ERR-INVALID-DATA)

    ;; Set reminder
    (map-set service-reminders
      { bike-id: bike-id, reminder-type: reminder-type }
      {
        last-service-block: stacks-block-height,
        interval-blocks: interval-blocks,
        next-reminder-block: (+ stacks-block-height interval-blocks),
        is-active: true
      }
    )

    (ok true)
  )
)

(define-public (update-bike-odometer (bike-id uint) (new-odometer uint))
  (begin
    ;; Verify bike ownership
    (asserts! (is-bike-owner tx-sender bike-id) ERR-NOT-AUTHORIZED)

    ;; Get current bike data
    (match (get-bike-details bike-id)
      bike-data
        (begin
          ;; Ensure new odometer is not less than current
          (asserts! (>= new-odometer (get odometer bike-data)) ERR-INVALID-DATA)

          ;; Update odometer
          (map-set bikes
            { bike-id: bike-id }
            (merge bike-data { odometer: new-odometer })
          )

          (ok true)
        )
      ERR-BIKE-NOT-FOUND
    )
  )
)

;; Admin functions (for shop verification)
(define-public (verify-shop (shop-id uint))
  (begin
    ;; Only contract owner can verify shops
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)

    ;; Get shop data and update verification status
    (match (get-shop-details shop-id)
      shop-data
        (begin
          (map-set bike-shops
            { shop-id: shop-id }
            (merge shop-data { is-verified: true })
          )
          (ok true)
        )
      ERR-SHOP-NOT-FOUND
    )
  )
)
