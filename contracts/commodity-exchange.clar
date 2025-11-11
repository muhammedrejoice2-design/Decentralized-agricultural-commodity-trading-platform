;; Decentralized Agricultural Commodity Trading Platform
;; Commodity Exchange Contract
;; Connects farmers directly with buyers, transparent pricing, quality verification, settlement

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-invalid-status (err u106))

;; Status constants
(define-constant status-listed u1)
(define-constant status-purchased u2)
(define-constant status-in-transit u3)
(define-constant status-delivered u4)
(define-constant status-completed u5)
(define-constant status-cancelled u6)

(define-data-var listing-nonce uint u0)
(define-data-var order-nonce uint u0)
(define-data-var verifier-nonce uint u0)

;; Registered farmers
(define-map farmers { farmer: principal } { registered: bool, cooperative-id: uint })

;; Quality verifiers
(define-map verifiers { verifier: principal } { authorized: bool, specialization: (string-ascii 50) })

;; Commodity listings
(define-map listings
  { listing-id: uint }
  {
    farmer: principal,
    commodity-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    price-per-unit: uint,
    quality-grade: (string-ascii 10),
    harvest-date: uint,
    location: (string-ascii 100),
    status: uint,
    created-at: uint
  }
)

;; Purchase orders
(define-map orders
  { order-id: uint }
  {
    listing-id: uint,
    buyer: principal,
    quantity: uint,
    total-price: uint,
    delivery-address: (string-ascii 200),
    status: uint,
    order-date: uint,
    delivery-date: (optional uint)
  }
)

;; Quality certifications
(define-map certifications
  { cert-id: uint }
  {
    listing-id: uint,
    verifier: principal,
    quality-score: uint,
    cert-hash: (buff 32),
    verified-at: uint
  }
)

;; Escrow balances
(define-map escrow { order-id: uint } { amount: uint })

;; Public functions

(define-public (register-farmer (cooperative-id uint))
  (begin
    (asserts! (is-none (map-get? farmers { farmer: tx-sender })) err-already-exists)
    (ok (map-set farmers { farmer: tx-sender } { registered: true, cooperative-id: cooperative-id }))
  )
)

(define-public (authorize-verifier (verifier principal) (specialization (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set verifiers { verifier: verifier } { authorized: true, specialization: specialization }))
  )
)

(define-public (create-listing
  (commodity-type (string-ascii 50))
  (quantity uint)
  (unit (string-ascii 20))
  (price-per-unit uint)
  (quality-grade (string-ascii 10))
  (harvest-date uint)
  (location (string-ascii 100)))
  (let ((listing-id (+ (var-get listing-nonce) u1)))
    (asserts! (is-farmer-registered tx-sender) err-not-authorized)
    (asserts! (> quantity u0) err-invalid-data)
    (asserts! (> price-per-unit u0) err-invalid-data)
    (map-set listings
      { listing-id: listing-id }
      {
        farmer: tx-sender,
        commodity-type: commodity-type,
        quantity: quantity,
        unit: unit,
        price-per-unit: price-per-unit,
        quality-grade: quality-grade,
        harvest-date: harvest-date,
        location: location,
        status: status-listed,
        created-at: stacks-block-height
      }
    )
    (var-set listing-nonce listing-id)
    (ok listing-id)
  )
)

(define-public (certify-quality
  (listing-id uint)
  (quality-score uint)
  (cert-hash (buff 32)))
  (let
    (
      (cert-id (+ (var-get verifier-nonce) u1))
      (listing (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
    )
    (asserts! (is-verifier-authorized tx-sender) err-not-authorized)
    (asserts! (<= quality-score u100) err-invalid-data)
    (map-set certifications
      { cert-id: cert-id }
      {
        listing-id: listing-id,
        verifier: tx-sender,
        quality-score: quality-score,
        cert-hash: cert-hash,
        verified-at: stacks-block-height
      }
    )
    (var-set verifier-nonce cert-id)
    (ok cert-id)
  )
)

(define-public (create-order
  (listing-id uint)
  (quantity uint)
  (delivery-address (string-ascii 200)))
  (let
    (
      (order-id (+ (var-get order-nonce) u1))
      (listing (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
      (total-price (* quantity (get price-per-unit listing)))
    )
    (asserts! (is-eq (get status listing) status-listed) err-invalid-status)
    (asserts! (<= quantity (get quantity listing)) err-invalid-data)
    (asserts! (> quantity u0) err-invalid-data)
    (try! (stx-transfer? total-price tx-sender (as-contract tx-sender)))
    (map-set orders
      { order-id: order-id }
      {
        listing-id: listing-id,
        buyer: tx-sender,
        quantity: quantity,
        total-price: total-price,
        delivery-address: delivery-address,
        status: status-purchased,
        order-date: stacks-block-height,
        delivery-date: none
      }
    )
    (map-set escrow { order-id: order-id } { amount: total-price })
    (map-set listings
      { listing-id: listing-id }
      (merge listing { status: status-purchased })
    )
    (var-set order-nonce order-id)
    (ok order-id)
  )
)

(define-public (confirm-delivery (order-id uint))
  (let
    (
      (order (unwrap! (map-get? orders { order-id: order-id }) err-not-found))
      (listing (unwrap! (map-get? listings { listing-id: (get listing-id order) }) err-not-found))
      (escrow-amount (unwrap! (get amount (map-get? escrow { order-id: order-id })) err-not-found))
    )
    (asserts! (is-eq tx-sender (get buyer order)) err-not-authorized)
    (asserts! (is-eq (get status order) status-in-transit) err-invalid-status)
    (try! (as-contract (stx-transfer? escrow-amount tx-sender (get farmer listing))))
    (map-delete escrow { order-id: order-id })
    (map-set orders
      { order-id: order-id }
      (merge order { status: status-completed, delivery-date: (some stacks-block-height) })
    )
    (ok true)
  )
)

(define-public (update-order-status (order-id uint) (new-status uint))
  (let
    (
      (order (unwrap! (map-get? orders { order-id: order-id }) err-not-found))
      (listing (unwrap! (map-get? listings { listing-id: (get listing-id order) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get farmer listing)) err-not-authorized)
    (ok (map-set orders { order-id: order-id } (merge order { status: new-status })))
  )
)

;; Read-only functions

(define-read-only (is-farmer-registered (farmer principal))
  (default-to false (get registered (map-get? farmers { farmer: farmer })))
)

(define-read-only (is-verifier-authorized (verifier principal))
  (default-to false (get authorized (map-get? verifiers { verifier: verifier })))
)

(define-read-only (get-listing (listing-id uint))
  (map-get? listings { listing-id: listing-id })
)

(define-read-only (get-order (order-id uint))
  (map-get? orders { order-id: order-id })
)

(define-read-only (get-certification (cert-id uint))
  (map-get? certifications { cert-id: cert-id })
)

(define-read-only (get-escrow-balance (order-id uint))
  (map-get? escrow { order-id: order-id })
)

(define-read-only (get-listing-nonce) (var-get listing-nonce))
(define-read-only (get-order-nonce) (var-get order-nonce))
(define-read-only (get-verifier-nonce) (var-get verifier-nonce))

;; title: commodity-exchange
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

