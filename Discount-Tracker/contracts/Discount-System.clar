;; Coupon Redemption Smart Contract
;; This contract manages creation, distribution, and redemption of digital coupons

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-redeemed (err u102))
(define-constant err-expired (err u103))
(define-constant err-not-authorized (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-max-redemptions (err u106))
(define-constant err-already-exists (err u107))

;; Data Variables
(define-data-var coupon-nonce uint u0)

;; Data Maps
(define-map coupons
  { coupon-id: uint }
  {
    merchant: principal,
    discount-percentage: uint,
    discount-amount: uint,
    expiry-block: uint,
    max-redemptions: uint,
    current-redemptions: uint,
    is-active: bool,
    description: (string-ascii 256)
  }
)

(define-map user-redemptions
  { user: principal, coupon-id: uint }
  {
    redeemed-at-block: uint,
    discount-applied: uint
  }
)

(define-map merchant-coupons
  { merchant: principal, index: uint }
  { coupon-id: uint }
)

(define-map merchant-coupon-count
  { merchant: principal }
  { count: uint }
)

;; Read-only functions

(define-read-only (get-coupon (coupon-id uint))
  (ok (map-get? coupons { coupon-id: coupon-id }))
)

(define-read-only (get-user-redemption (user principal) (coupon-id uint))
  (ok (map-get? user-redemptions { user: user, coupon-id: coupon-id }))
)

(define-read-only (has-user-redeemed (user principal) (coupon-id uint))
  (ok (is-some (map-get? user-redemptions { user: user, coupon-id: coupon-id })))
)

(define-read-only (is-coupon-valid (coupon-id uint))
  (match (map-get? coupons { coupon-id: coupon-id })
    coupon
    (ok (and 
      (get is-active coupon)
      (< stacks-block-height (get expiry-block coupon))
      (< (get current-redemptions coupon) (get max-redemptions coupon))
    ))
    (ok false)
  )
)

(define-read-only (get-merchant-coupon-count (merchant principal))
  (ok (default-to u0 (get count (map-get? merchant-coupon-count { merchant: merchant }))))
)

(define-read-only (get-merchant-coupon-at-index (merchant principal) (index uint))
  (ok (map-get? merchant-coupons { merchant: merchant, index: index }))
)

(define-read-only (calculate-discount (coupon-id uint) (purchase-amount uint))
  (match (map-get? coupons { coupon-id: coupon-id })
    coupon
    (let
      (
        (percentage-discount (/ (* purchase-amount (get discount-percentage coupon)) u100))
        (flat-discount (get discount-amount coupon))
        (final-discount (if (> percentage-discount u0) percentage-discount flat-discount))
      )
      (ok (if (> final-discount purchase-amount) purchase-amount final-discount))
    )
    err-not-found
  )
)

;; Public functions

(define-public (create-coupon 
  (discount-percentage uint)
  (discount-amount uint)
  (expiry-blocks uint)
  (max-redemptions uint)
  (description (string-ascii 256))
)
  (let
    (
      (coupon-id (+ (var-get coupon-nonce) u1))
      (merchant tx-sender)
      (merchant-count (default-to u0 (get count (map-get? merchant-coupon-count { merchant: merchant }))))
    )
    ;; Input validation
    (asserts! (or (> discount-percentage u0) (> discount-amount u0)) err-invalid-amount)
    (asserts! (<= discount-percentage u100) err-invalid-amount)
    (asserts! (> max-redemptions u0) err-invalid-amount)
    (asserts! (> expiry-blocks u0) err-invalid-amount)
    (asserts! (> (len description) u0) err-invalid-amount)
    
    (let
      (
        (expiry-block (+ stacks-block-height expiry-blocks))
      )
      (map-set coupons
        { coupon-id: coupon-id }
        {
          merchant: merchant,
          discount-percentage: discount-percentage,
          discount-amount: discount-amount,
          expiry-block: expiry-block,
          max-redemptions: max-redemptions,
          current-redemptions: u0,
          is-active: true,
          description: description
        }
      )
      
      (map-set merchant-coupons
        { merchant: merchant, index: merchant-count }
        { coupon-id: coupon-id }
      )
      
      (map-set merchant-coupon-count
        { merchant: merchant }
        { count: (+ merchant-count u1) }
      )
      
      (var-set coupon-nonce coupon-id)
      (ok coupon-id)
    )
  )
)

(define-public (redeem-coupon (coupon-id uint) (purchase-amount uint))
  ;; Validate inputs first
  (begin
    (asserts! (> coupon-id u0) err-invalid-amount)
    (asserts! (> purchase-amount u0) err-invalid-amount)
    
    (let
      (
        (user tx-sender)
        (coupon (unwrap! (map-get? coupons { coupon-id: coupon-id }) err-not-found))
        (already-redeemed (is-some (map-get? user-redemptions { user: user, coupon-id: coupon-id })))
      )
      (asserts! (not already-redeemed) err-already-redeemed)
      (asserts! (get is-active coupon) err-not-authorized)
      (asserts! (< stacks-block-height (get expiry-block coupon)) err-expired)
      (asserts! (< (get current-redemptions coupon) (get max-redemptions coupon)) err-max-redemptions)
      
      (let
        (
          (percentage-discount (/ (* purchase-amount (get discount-percentage coupon)) u100))
          (flat-discount (get discount-amount coupon))
          (final-discount (if (> percentage-discount u0) percentage-discount flat-discount))
          (applied-discount (if (> final-discount purchase-amount) purchase-amount final-discount))
        )
        
        (map-set user-redemptions
          { user: user, coupon-id: coupon-id }
          {
            redeemed-at-block: stacks-block-height,
            discount-applied: applied-discount
          }
        )
        
        (map-set coupons
          { coupon-id: coupon-id }
          (merge coupon { current-redemptions: (+ (get current-redemptions coupon) u1) })
        )
        
        (ok applied-discount)
      )
    )
  )
)

(define-public (deactivate-coupon (coupon-id uint))
  (begin
    ;; Validate coupon-id
    (asserts! (> coupon-id u0) err-invalid-amount)
    
    (let
      (
        (coupon (unwrap! (map-get? coupons { coupon-id: coupon-id }) err-not-found))
      )
      (asserts! (is-eq tx-sender (get merchant coupon)) err-not-authorized)
      
      (map-set coupons
        { coupon-id: coupon-id }
        (merge coupon { is-active: false })
      )
      (ok true)
    )
  )
)

(define-public (reactivate-coupon (coupon-id uint))
  (begin
    ;; Validate coupon-id
    (asserts! (> coupon-id u0) err-invalid-amount)
    
    (let
      (
        (coupon (unwrap! (map-get? coupons { coupon-id: coupon-id }) err-not-found))
      )
      (asserts! (is-eq tx-sender (get merchant coupon)) err-not-authorized)
      (asserts! (< stacks-block-height (get expiry-block coupon)) err-expired)
      
      (map-set coupons
        { coupon-id: coupon-id }
        (merge coupon { is-active: true })
      )
      (ok true)
    )
  )
)

(define-public (extend-coupon-expiry (coupon-id uint) (additional-blocks uint))
  (begin
    ;; Validate inputs
    (asserts! (> coupon-id u0) err-invalid-amount)
    (asserts! (> additional-blocks u0) err-invalid-amount)
    
    (let
      (
        (coupon (unwrap! (map-get? coupons { coupon-id: coupon-id }) err-not-found))
        (new-expiry (+ (get expiry-block coupon) additional-blocks))
      )
      (asserts! (is-eq tx-sender (get merchant coupon)) err-not-authorized)
      
      (map-set coupons
        { coupon-id: coupon-id }
        (merge coupon { expiry-block: new-expiry })
      )
      (ok new-expiry)
    )
  )
)

(define-public (increase-max-redemptions (coupon-id uint) (additional-redemptions uint))
  (begin
    ;; Validate inputs
    (asserts! (> coupon-id u0) err-invalid-amount)
    (asserts! (> additional-redemptions u0) err-invalid-amount)
    
    (let
      (
        (coupon (unwrap! (map-get? coupons { coupon-id: coupon-id }) err-not-found))
        (new-max (+ (get max-redemptions coupon) additional-redemptions))
      )
      (asserts! (is-eq tx-sender (get merchant coupon)) err-not-authorized)
      
      (map-set coupons
        { coupon-id: coupon-id }
        (merge coupon { max-redemptions: new-max })
      )
      (ok new-max)
    )
  )
)