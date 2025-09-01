
;; title: authenticity-registry
;; version: 1.0.0
;; summary: Luxury goods authenticity verification system
;; description: Manages manufacturer registration, product authentication, and ownership tracking

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-EXISTS (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-MANUFACTURER (err u103))
(define-constant ERR-ALREADY-VERIFIED (err u104))
(define-constant ERR-NOT-OWNER (err u105))

;; data vars
(define-data-var next-product-id uint u1)
(define-data-var next-manufacturer-id uint u1)

;; data maps
(define-map manufacturers uint {
  name: (string-ascii 50),
  wallet: principal,
  verified: bool,
  registration-block: uint
})

(define-map products uint {
  manufacturer-id: uint,
  name: (string-ascii 100),
  category: (string-ascii 30),
  serial-number: (string-ascii 50),
  creation-block: uint,
  verified: bool,
  metadata-uri: (optional (string-ascii 200))
})

(define-map product-ownership uint {
  owner: principal,
  transfer-history: (list 10 {previous-owner: principal, transfer-block: uint})
})

(define-map manufacturer-products uint (list 100 uint))
(define-map manufacturer-lookup principal uint)
(define-map product-serial-lookup (string-ascii 50) uint)

;; public functions

;; Register a new manufacturer
(define-public (register-manufacturer (name (string-ascii 50)))
  (let ((manufacturer-id (var-get next-manufacturer-id)))
    (asserts! (is-none (map-get? manufacturer-lookup tx-sender)) ERR-ALREADY-EXISTS)
    (map-set manufacturers manufacturer-id {
      name: name,
      wallet: tx-sender,
      verified: false,
      registration-block: stacks-block-height
    })
    (map-set manufacturer-lookup tx-sender manufacturer-id)
    (var-set next-manufacturer-id (+ manufacturer-id u1))
    (ok manufacturer-id)
  )
)

;; Verify manufacturer (only contract owner)
(define-public (verify-manufacturer (manufacturer-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? manufacturers manufacturer-id)
      manufacturer-data
      (begin
        (map-set manufacturers manufacturer-id (merge manufacturer-data {verified: true}))
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Create authenticated product
(define-public (create-product (name (string-ascii 100)) (category (string-ascii 30)) 
                              (serial-number (string-ascii 50)) (metadata-uri (optional (string-ascii 200))))
  (let ((product-id (var-get next-product-id))
        (manufacturer-id-opt (map-get? manufacturer-lookup tx-sender)))
    (asserts! (is-some manufacturer-id-opt) ERR-INVALID-MANUFACTURER)
    (let ((manufacturer-id (unwrap-panic manufacturer-id-opt))
          (manufacturer (unwrap! (map-get? manufacturers manufacturer-id) ERR-NOT-FOUND)))
      (asserts! (get verified manufacturer) ERR-NOT-AUTHORIZED)
      (asserts! (is-none (map-get? product-serial-lookup serial-number)) ERR-ALREADY-EXISTS)
      
      ;; Create product
      (map-set products product-id {
        manufacturer-id: manufacturer-id,
        name: name,
        category: category,
        serial-number: serial-number,
        creation-block: stacks-block-height,
        verified: true,
        metadata-uri: metadata-uri
      })
      
      ;; Set initial ownership
      (map-set product-ownership product-id {
        owner: tx-sender,
        transfer-history: (list)
      })
      
      ;; Update mappings
      (map-set product-serial-lookup serial-number product-id)
      (let ((current-products (default-to (list) (map-get? manufacturer-products manufacturer-id))))
        (map-set manufacturer-products manufacturer-id (unwrap! (as-max-len? (append current-products product-id) u100) ERR-NOT-FOUND))
      )
      
      (var-set next-product-id (+ product-id u1))
      (ok product-id)
    )
  )
)

;; Transfer product ownership
(define-public (transfer-ownership (product-id uint) (new-owner principal))
  (let ((current-ownership (unwrap! (map-get? product-ownership product-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner current-ownership)) ERR-NOT-OWNER)
    (let ((new-transfer {previous-owner: tx-sender, transfer-block: stacks-block-height})
          (updated-history (unwrap! (as-max-len? (append (get transfer-history current-ownership) new-transfer) u10) ERR-NOT-FOUND)))
      (map-set product-ownership product-id {
        owner: new-owner,
        transfer-history: updated-history
      })
      (ok true)
    )
  )
)

;; read only functions

;; Get manufacturer details
(define-read-only (get-manufacturer (manufacturer-id uint))
  (map-get? manufacturers manufacturer-id)
)

;; Get manufacturer by wallet
(define-read-only (get-manufacturer-by-wallet (wallet principal))
  (match (map-get? manufacturer-lookup wallet)
    manufacturer-id (map-get? manufacturers manufacturer-id)
    none
  )
)

;; Get product details
(define-read-only (get-product (product-id uint))
  (map-get? products product-id)
)

;; Get product by serial number
(define-read-only (get-product-by-serial (serial-number (string-ascii 50)))
  (match (map-get? product-serial-lookup serial-number)
    product-id (map-get? products product-id)
    none
  )
)

;; Get product ownership
(define-read-only (get-ownership (product-id uint))
  (map-get? product-ownership product-id)
)

;; Get manufacturer's products
(define-read-only (get-manufacturer-products (manufacturer-id uint))
  (default-to (list) (map-get? manufacturer-products manufacturer-id))
)

;; Verify product authenticity
(define-read-only (verify-authenticity (product-id uint))
  (match (map-get? products product-id)
    product (get verified product)
    false
  )
)
