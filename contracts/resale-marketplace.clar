
;; title: resale-marketplace
;; version: 1.0.0
;; summary: Luxury goods resale marketplace with authenticity integration
;; description: Facilitates secure trading of authenticated luxury goods

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-LISTED (err u202))
(define-constant ERR-NOT-OWNER (err u203))
(define-constant ERR-INSUFFICIENT-FUNDS (err u204))
(define-constant ERR-SELF-PURCHASE (err u205))
(define-constant ERR-INVALID-PRICE (err u206))
(define-constant ERR-LISTING-EXPIRED (err u207))
(define-constant ERR-NOT-VERIFIED (err u208))

;; Platform fee (2.5% in basis points)
(define-constant PLATFORM-FEE-BPS u250)
(define-constant BASIS-POINTS u10000)

;; data vars
(define-data-var next-listing-id uint u1)
(define-data-var platform-wallet principal CONTRACT-OWNER)

;; data maps
(define-map listings uint {
  seller: principal,
  product-id: uint,
  price: uint,
  currency: (string-ascii 10),
  listing-block: uint,
  expiry-block: uint,
  active: bool,
  description: (string-ascii 500)
})

(define-map product-listings uint (optional uint))
(define-map seller-listings principal (list 50 uint))
(define-map completed-sales uint {
  listing-id: uint,
  buyer: principal,
  final-price: uint,
  sale-block: uint,
  platform-fee: uint
})

;; public functions

;; List product for sale
(define-public (list-product (product-id uint) (price uint) (currency (string-ascii 10)) 
                            (duration-blocks uint) (description (string-ascii 500)))
  (let ((listing-id (var-get next-listing-id)))
    (asserts! (> price u0) ERR-INVALID-PRICE)
    (asserts! (> duration-blocks u0) ERR-INVALID-PRICE)
    (asserts! (is-none (map-get? product-listings product-id)) ERR-ALREADY-LISTED)
    
    ;; Verify product ownership through authenticity contract
    (let ((ownership-data (unwrap! (contract-call? .authenticity-registry get-ownership product-id) ERR-NOT-FOUND)))
      (asserts! (is-eq tx-sender (get owner ownership-data)) ERR-NOT-OWNER)
    )
    
    ;; Verify product authenticity
    (let ((is-authentic (contract-call? .authenticity-registry verify-authenticity product-id)))
      (asserts! is-authentic ERR-NOT-VERIFIED)
    )
    
    ;; Create listing
    (map-set listings listing-id {
      seller: tx-sender,
      product-id: product-id,
      price: price,
      currency: currency,
      listing-block: stacks-block-height,
      expiry-block: (+ stacks-block-height duration-blocks),
      active: true,
      description: description
    })
    
    ;; Update mappings
    (map-set product-listings product-id (some listing-id))
    (let ((current-listings (default-to (list) (map-get? seller-listings tx-sender))))
      (map-set seller-listings tx-sender 
        (unwrap! (as-max-len? (append current-listings listing-id) u50) ERR-NOT-FOUND))
    )
    
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

;; Cancel listing
(define-public (cancel-listing (listing-id uint))
  (let ((listing (unwrap! (map-get? listings listing-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get seller listing)) ERR-NOT-OWNER)
    (asserts! (get active listing) ERR-NOT-FOUND)
    
    ;; Deactivate listing
    (map-set listings listing-id (merge listing {active: false}))
    
    ;; Remove from product-listings
    (map-set product-listings (get product-id listing) none)
    
    (ok true)
  )
)

;; Purchase product
(define-public (purchase-product (listing-id uint))
  (let ((listing (unwrap! (map-get? listings listing-id) ERR-NOT-FOUND)))
    (asserts! (get active listing) ERR-NOT-FOUND)
    (asserts! (<= stacks-block-height (get expiry-block listing)) ERR-LISTING-EXPIRED)
    (asserts! (not (is-eq tx-sender (get seller listing))) ERR-SELF-PURCHASE)
    
    (let ((sale-price (get price listing))
          (platform-fee (/ (* sale-price PLATFORM-FEE-BPS) BASIS-POINTS))
          (seller-amount (- sale-price platform-fee))
          (seller (get seller listing))
          (product-id (get product-id listing)))
      
      ;; Transfer ownership in authenticity contract
      (unwrap! (contract-call? .authenticity-registry transfer-ownership product-id tx-sender) ERR-NOT-AUTHORIZED)
      
      ;; Transfer STX (simplified - in real implementation would handle different currencies)
      (unwrap! (stx-transfer? seller-amount tx-sender seller) ERR-INSUFFICIENT-FUNDS)
      (unwrap! (stx-transfer? platform-fee tx-sender (var-get platform-wallet)) ERR-INSUFFICIENT-FUNDS)
      
      ;; Record sale
      (map-set completed-sales listing-id {
        listing-id: listing-id,
        buyer: tx-sender,
        final-price: sale-price,
        sale-block: stacks-block-height,
        platform-fee: platform-fee
      })
      
      ;; Deactivate listing
      (map-set listings listing-id (merge listing {active: false}))
      (map-set product-listings product-id none)
      
      (ok true)
    )
  )
)

;; Update listing price
(define-public (update-price (listing-id uint) (new-price uint))
  (let ((listing (unwrap! (map-get? listings listing-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get seller listing)) ERR-NOT-OWNER)
    (asserts! (get active listing) ERR-NOT-FOUND)
    (asserts! (> new-price u0) ERR-INVALID-PRICE)
    
    (map-set listings listing-id (merge listing {price: new-price}))
    (ok true)
  )
)

;; Set platform wallet (contract owner only)
(define-public (set-platform-wallet (new-wallet principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set platform-wallet new-wallet)
    (ok true)
  )
)

;; read only functions

;; Get listing details
(define-read-only (get-listing (listing-id uint))
  (map-get? listings listing-id)
)

;; Get active listing for product
(define-read-only (get-product-listing (product-id uint))
  (match (map-get? product-listings product-id)
    listing-id 
    (match listing-id
      id (map-get? listings id)
      none
    )
    none
  )
)

;; Get seller's listings
(define-read-only (get-seller-listings (seller principal))
  (default-to (list) (map-get? seller-listings seller))
)

;; Get sale details
(define-read-only (get-sale (listing-id uint))
  (map-get? completed-sales listing-id)
)

;; Check if listing is expired
(define-read-only (is-listing-expired (listing-id uint))
  (match (map-get? listings listing-id)
    listing (> stacks-block-height (get expiry-block listing))
    true
  )
)

;; Calculate fees for a price
(define-read-only (calculate-fees (price uint))
  (let ((platform-fee (/ (* price PLATFORM-FEE-BPS) BASIS-POINTS)))
    {
      platform-fee: platform-fee,
      seller-amount: (- price platform-fee),
      total-cost: price
    }
  )
)

;; Get platform wallet
(define-read-only (get-platform-wallet)
  (var-get platform-wallet)
)

;; private functions

;; Helper to check if listing is active and not expired
(define-private (is-listing-available (listing-id uint))
  (match (map-get? listings listing-id)
    listing 
    (and 
      (get active listing)
      (<= stacks-block-height (get expiry-block listing))
    )
    false
  )
)
