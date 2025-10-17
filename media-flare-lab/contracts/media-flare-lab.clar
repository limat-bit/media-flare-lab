;; MediaFlare - Decentralized Content Monetization Platform
;; A smart contract for content registration, ownership, and revenue distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-price (err u104))
(define-constant err-insufficient-payment (err u105))

;; Data Variables
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (250 basis points)
(define-data-var content-id-nonce uint u0)

;; Data Maps
(define-map content-registry
  uint
  {
    creator: principal,
    content-hash: (string-ascii 64),
    title: (string-utf8 100),
    price: uint,
    total-revenue: uint,
    consumption-count: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map content-ownership
  { content-id: uint, owner: principal }
  { ownership-percentage: uint }
)

(define-map creator-earnings
  principal
  { total-earned: uint, withdrawn: uint }
)

(define-map content-consumers
  { content-id: uint, consumer: principal }
  { purchased-at: uint, access-granted: bool }
)

;; Read-only functions
(define-read-only (get-content (content-id uint))
  (map-get? content-registry content-id)
)

(define-read-only (get-creator-earnings (creator principal))
  (default-to 
    { total-earned: u0, withdrawn: u0 }
    (map-get? creator-earnings creator)
  )
)

(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

(define-read-only (has-access (content-id uint) (consumer principal))
  (match (map-get? content-consumers { content-id: content-id, consumer: consumer })
    access-data (get access-granted access-data)
    false
  )
)

(define-read-only (get-ownership (content-id uint) (owner principal))
  (map-get? content-ownership { content-id: content-id, owner: owner })
)

;; Public functions

;; Register new content
(define-public (register-content 
  (content-hash (string-ascii 64))
  (title (string-utf8 100))
  (price uint)
)
  (let
    (
      (new-content-id (+ (var-get content-id-nonce) u1))
    )
    (asserts! (> price u0) err-invalid-price)
    
    ;; Increment nonce
    (var-set content-id-nonce new-content-id)
    
    ;; Register content
    (map-set content-registry new-content-id {
      creator: tx-sender,
      content-hash: content-hash,
      title: title,
      price: price,
      total-revenue: u0,
      consumption-count: u0,
      created-at: block-height,
      is-active: true
    })
    
    ;; Set full ownership to creator
    (map-set content-ownership 
      { content-id: new-content-id, owner: tx-sender }
      { ownership-percentage: u10000 } ;; 100% in basis points
    )
    
    (ok new-content-id)
  )
)

;; Purchase content access
(define-public (purchase-content (content-id uint))
  (let
    (
      (content (unwrap! (map-get? content-registry content-id) err-not-found))
      (content-price (get price content))
      (creator (get creator content))
      (platform-fee (/ (* content-price (var-get platform-fee-percentage)) u10000))
      (creator-payment (- content-price platform-fee))
    )
    (asserts! (get is-active content) err-not-found)
    (asserts! (> content-price u0) err-invalid-price)
    
    ;; Transfer payment from consumer to creator
    (try! (stx-transfer? creator-payment tx-sender creator))
    
    ;; Transfer platform fee to contract owner
    (try! (stx-transfer? platform-fee tx-sender contract-owner))
    
    ;; Grant access
    (map-set content-consumers
      { content-id: content-id, consumer: tx-sender }
      { purchased-at: block-height, access-granted: true }
    )
    
    ;; Update content stats
    (map-set content-registry content-id
      (merge content {
        total-revenue: (+ (get total-revenue content) content-price),
        consumption-count: (+ (get consumption-count content) u1)
      })
    )
    
    ;; Update creator earnings
    (let
      (
        (current-earnings (get-creator-earnings creator))
      )
      (map-set creator-earnings creator {
        total-earned: (+ (get total-earned current-earnings) creator-payment),
        withdrawn: (get withdrawn current-earnings)
      })
    )
    
    (ok true)
  )
)

;; Update content price
(define-public (update-content-price (content-id uint) (new-price uint))
  (let
    (
      (content (unwrap! (map-get? content-registry content-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator content)) err-unauthorized)
    (asserts! (> new-price u0) err-invalid-price)
    
    (map-set content-registry content-id
      (merge content { price: new-price })
    )
    
    (ok true)
  )
)

;; Deactivate content
(define-public (deactivate-content (content-id uint))
  (let
    (
      (content (unwrap! (map-get? content-registry content-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator content)) err-unauthorized)
    
    (map-set content-registry content-id
      (merge content { is-active: false })
    )
    
    (ok true)
  )
)

;; Admin function to update platform fee
(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-price) ;; Max 10%
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)