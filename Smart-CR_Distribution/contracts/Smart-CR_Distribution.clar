;; Smart Contract Royalty Distribution for Creative Works
;; This contract manages creative work registration, sales, and automatic royalty distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-parameters (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-invalid-percentage (err u106))
(define-constant err-max-royalties-exceeded (err u107))
(define-constant err-work-not-active (err u108))
(define-constant err-invalid-price (err u109))
(define-constant err-self-purchase (err u110))

;; Data Variables
(define-data-var next-work-id uint u1)
(define-data-var next-sale-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% platform fee (basis points)
(define-data-var max-royalty-recipients uint u10) ;; Maximum 10 royalty recipients per work
(define-data-var min-work-price uint u100000) ;; Minimum price 0.1 STX in microSTX

;; Data Maps
(define-map creative-works
  { work-id: uint }
  {
    creator: principal,
    title: (string-utf8 256),
    description: (string-utf8 1024),
    content-hash: (buff 32), ;; IPFS hash or similar
    work-type: (string-ascii 50), ;; "music", "art", "book", "video", etc.
    price: uint, ;; Price in microSTX
    total-supply: uint, ;; Total number of copies/licenses
    sold-count: uint,
    creation-timestamp: uint,
    is-active: bool,
    royalty-percentage: uint ;; Primary royalty percentage in basis points (e.g., 1000 = 10%)
  }
)

(define-map work-royalties
  { work-id: uint, recipient: principal }
  {
    percentage: uint, ;; Percentage in basis points (e.g., 500 = 5%)
    recipient-type: (string-ascii 20), ;; "creator", "collaborator", "investor", "platform"
    added-timestamp: uint
  }
)

(define-map sales
  { sale-id: uint }
  {
    work-id: uint,
    buyer: principal,
    seller: principal,
    sale-price: uint,
    sale-timestamp: uint,
    royalties-distributed: bool,
    platform-fee-paid: uint,
    total-royalties-paid: uint
  }
)

(define-map user-works
  { user: principal, work-id: uint }
  {
    purchase-timestamp: uint,
    purchase-price: uint,
    resale-allowed: bool
  }
)

(define-map work-statistics
  { work-id: uint }
  {
    total-revenue: uint,
    total-royalties-paid: uint,
    unique-buyers: uint,
    average-sale-price: uint
  }
)

(define-map royalty-earnings
  { recipient: principal }
  {
    total-earned: uint,
    total-withdrawn: uint,
    pending-balance: uint
  }
)

;; Fixed platform-earnings map - using a dummy key since we only need one record
(define-map platform-earnings
  { id: uint }
  {
    total-fees: uint,
    total-withdrawn: uint,
    pending-balance: uint
  }
)

;; Read-only functions
(define-read-only (get-creative-work (work-id uint))
  (map-get? creative-works { work-id: work-id })
)

(define-read-only (get-sale (sale-id uint))
  (map-get? sales { sale-id: sale-id })
)

(define-read-only (get-work-royalty (work-id uint) (recipient principal))
  (map-get? work-royalties { work-id: work-id, recipient: recipient })
)

(define-read-only (get-user-work (user principal) (work-id uint))
  (map-get? user-works { user: user, work-id: work-id })
)

(define-read-only (get-work-statistics (work-id uint))
  (map-get? work-statistics { work-id: work-id })
)

(define-read-only (get-royalty-earnings (recipient principal))
  (map-get? royalty-earnings { recipient: recipient })
)

(define-read-only (get-platform-earnings)
  (map-get? platform-earnings { id: u0 })
)

(define-read-only (get-platform-fee-percentage)
  (var-get platform-fee-percentage)
)

(define-read-only (calculate-royalty-amount (sale-price uint) (royalty-percentage uint))
  (/ (* sale-price royalty-percentage) u10000)
)

(define-read-only (calculate-platform-fee (sale-price uint))
  (/ (* sale-price (var-get platform-fee-percentage)) u10000)
)

(define-read-only (is-work-owner (work-id uint) (user principal))
  (is-some (map-get? user-works { user: user, work-id: work-id }))
)

;; Public functions

;; Register a new creative work
(define-public (register-creative-work 
  (title (string-utf8 256))
  (description (string-utf8 1024))
  (content-hash (buff 32))
  (work-type (string-ascii 50))
  (price uint)
  (total-supply uint)
  (royalty-percentage uint)
  (current-timestamp uint)
)
  (let 
    (
      (work-id (var-get next-work-id))
    )
    (asserts! (> price (var-get min-work-price)) err-invalid-price)
    (asserts! (> total-supply u0) err-invalid-parameters)
    (asserts! (<= royalty-percentage u5000) err-invalid-percentage) ;; Max 50% royalty
    (asserts! (> current-timestamp u0) err-invalid-parameters)
    
    ;; Create work record
    (map-set creative-works
      { work-id: work-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        content-hash: content-hash,
        work-type: work-type,
        price: price,
        total-supply: total-supply,
        sold-count: u0,
        creation-timestamp: current-timestamp,
        is-active: true,
        royalty-percentage: royalty-percentage
      }
    )
    
    ;; Set creator as primary royalty recipient
    (map-set work-royalties
      { work-id: work-id, recipient: tx-sender }
      {
        percentage: royalty-percentage,
        recipient-type: "creator",
        added-timestamp: current-timestamp
      }
    )
    
    ;; Initialize work statistics
    (map-set work-statistics
      { work-id: work-id }
      {
        total-revenue: u0,
        total-royalties-paid: u0,
        unique-buyers: u0,
        average-sale-price: price
      }
    )
    
    ;; Initialize royalty earnings for creator
    (let 
      (
        (current-earnings (default-to 
          { total-earned: u0, total-withdrawn: u0, pending-balance: u0 }
          (get-royalty-earnings tx-sender)
        ))
      )
      (map-set royalty-earnings
        { recipient: tx-sender }
        current-earnings
      )
    )
    
    ;; Increment next work ID
    (var-set next-work-id (+ work-id u1))
    
    (ok work-id)
  )
)

;; Add royalty recipient to a work
(define-public (add-royalty-recipient 
  (work-id uint)
  (recipient principal)
  (percentage uint)
  (recipient-type (string-ascii 20))
  (current-timestamp uint)
)
  (let 
    (
      (work (unwrap! (get-creative-work work-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator work)) err-unauthorized)
    (asserts! (> percentage u0) err-invalid-percentage)
    (asserts! (<= percentage u2000) err-invalid-percentage) ;; Max 20% for additional recipients
    (asserts! (is-none (get-work-royalty work-id recipient)) err-already-exists)
    (asserts! (> current-timestamp u0) err-invalid-parameters)
    
    ;; Add royalty recipient
    (map-set work-royalties
      { work-id: work-id, recipient: recipient }
      {
        percentage: percentage,
        recipient-type: recipient-type,
        added-timestamp: current-timestamp
      }
    )
    
    ;; Initialize royalty earnings for new recipient
    (let 
      (
        (current-earnings (default-to 
          { total-earned: u0, total-withdrawn: u0, pending-balance: u0 }
          (get-royalty-earnings recipient)
        ))
      )
      (map-set royalty-earnings
        { recipient: recipient }
        current-earnings
      )
    )
    
    (ok true)
  )
)

;; Purchase a creative work (primary sale)
(define-public (purchase-work (work-id uint) (current-timestamp uint))
  (let 
    (
      (work (unwrap! (get-creative-work work-id) err-not-found))
      (sale-id (var-get next-sale-id))
      (platform-fee (calculate-platform-fee (get price work)))
      (net-amount (- (get price work) platform-fee))
    )
    (asserts! (get is-active work) err-work-not-active)
    (asserts! (< (get sold-count work) (get total-supply work)) err-invalid-parameters)
    (asserts! (not (is-eq tx-sender (get creator work))) err-self-purchase)
    (asserts! (> current-timestamp u0) err-invalid-parameters)
    
    ;; Check if user already owns this work
    (asserts! (is-none (get-user-work tx-sender work-id)) err-already-exists)
    
    ;; Transfer payment from buyer to contract
    (try! (stx-transfer? (get price work) tx-sender (as-contract tx-sender)))
    
    ;; Record sale
    (map-set sales
      { sale-id: sale-id }
      {
        work-id: work-id,
        buyer: tx-sender,
        seller: (get creator work),
        sale-price: (get price work),
        sale-timestamp: current-timestamp,
        royalties-distributed: false,
        platform-fee-paid: platform-fee,
        total-royalties-paid: u0
      }
    )
    
    ;; Record user ownership
    (map-set user-works
      { user: tx-sender, work-id: work-id }
      {
        purchase-timestamp: current-timestamp,
        purchase-price: (get price work),
        resale-allowed: true
      }
    )
    
    ;; Update work sold count
    (map-set creative-works
      { work-id: work-id }
      (merge work { sold-count: (+ (get sold-count work) u1) })
    )
    
    ;; Transfer net amount to creator
    (try! (as-contract (stx-transfer? net-amount tx-sender (get creator work))))
    
    ;; Update platform earnings
    (let 
      (
        (current-platform-earnings (default-to 
          { total-fees: u0, total-withdrawn: u0, pending-balance: u0 }
          (get-platform-earnings)
        ))
      )
      (map-set platform-earnings
        { id: u0 }
        {
          total-fees: (+ (get total-fees current-platform-earnings) platform-fee),
          total-withdrawn: (get total-withdrawn current-platform-earnings),
          pending-balance: (+ (get pending-balance current-platform-earnings) platform-fee)
        }
      )
    )
    
    ;; Update work statistics
    (update-work-statistics work-id (get price work))
    
    ;; Increment sale ID
    (var-set next-sale-id (+ sale-id u1))
    
    (ok sale-id)
  )
)

;; Resell a work (secondary sale with royalties)
(define-public (resell-work 
  (work-id uint) 
  (buyer principal) 
  (sale-price uint) 
  (current-timestamp uint)
)
  (let 
    (
      (work (unwrap! (get-creative-work work-id) err-not-found))
      (user-ownership (unwrap! (get-user-work tx-sender work-id) err-unauthorized))
      (sale-id (var-get next-sale-id))
      (platform-fee (calculate-platform-fee sale-price))
      (total-royalties (calculate-royalty-amount sale-price (get royalty-percentage work)))
      (seller-proceeds (- sale-price (+ platform-fee total-royalties)))
    )
    (asserts! (get resale-allowed user-ownership) err-unauthorized)
    (asserts! (> sale-price (var-get min-work-price)) err-invalid-price)
    (asserts! (not (is-eq tx-sender buyer)) err-self-purchase)
    (asserts! (> current-timestamp u0) err-invalid-parameters)
    
    ;; Check if buyer already owns this work
    (asserts! (is-none (get-user-work buyer work-id)) err-already-exists)
    
    ;; Transfer payment from buyer to contract
    (try! (stx-transfer? sale-price buyer (as-contract tx-sender)))
    
    ;; Record sale
    (map-set sales
      { sale-id: sale-id }
      {
        work-id: work-id,
        buyer: buyer,
        seller: tx-sender,
        sale-price: sale-price,
        sale-timestamp: current-timestamp,
        royalties-distributed: false,
        platform-fee-paid: platform-fee,
        total-royalties-paid: total-royalties
      }
    )
    
    ;; Transfer ownership from seller to buyer
    (map-delete user-works { user: tx-sender, work-id: work-id })
    (map-set user-works
      { user: buyer, work-id: work-id }
      {
        purchase-timestamp: current-timestamp,
        purchase-price: sale-price,
        resale-allowed: true
      }
    )
    
    ;; Transfer proceeds to seller
    (try! (as-contract (stx-transfer? seller-proceeds tx-sender tx-sender)))
    
    ;; Distribute royalties
    (try! (distribute-royalties work-id total-royalties))
    
    ;; Update platform earnings
    (let 
      (
        (current-platform-earnings (default-to 
          { total-fees: u0, total-withdrawn: u0, pending-balance: u0 }
          (get-platform-earnings)
        ))
      )
      (map-set platform-earnings
        { id: u0 }
        {
          total-fees: (+ (get total-fees current-platform-earnings) platform-fee),
          total-withdrawn: (get total-withdrawn current-platform-earnings),
          pending-balance: (+ (get pending-balance current-platform-earnings) platform-fee)
        }
      )
    )
    
    ;; Mark sale as royalties distributed
    (map-set sales
      { sale-id: sale-id }
      (merge (unwrap-panic (get-sale sale-id)) { royalties-distributed: true })
    )
    
    ;; Update work statistics
    (update-work-statistics work-id sale-price)
    
    ;; Increment sale ID
    (var-set next-sale-id (+ sale-id u1))
    
    (ok sale-id)
  )
)

;; Withdraw royalty earnings
(define-public (withdraw-royalty-earnings)
  (let 
    (
      (earnings (unwrap! (get-royalty-earnings tx-sender) err-not-found))
    )
    (asserts! (> (get pending-balance earnings) u0) err-insufficient-funds)
    
    ;; Transfer pending balance to recipient
    (try! (as-contract (stx-transfer? (get pending-balance earnings) tx-sender tx-sender)))
    
    ;; Update earnings record
    (map-set royalty-earnings
      { recipient: tx-sender }
      {
        total-earned: (get total-earned earnings),
        total-withdrawn: (+ (get total-withdrawn earnings) (get pending-balance earnings)),
        pending-balance: u0
      }
    )
    
    (ok (get pending-balance earnings))
  )
)

;; Withdraw platform earnings (owner only)
(define-public (withdraw-platform-earnings)
  (let 
    (
      (earnings (unwrap! (get-platform-earnings) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> (get pending-balance earnings) u0) err-insufficient-funds)
    
    ;; Transfer pending balance to owner
    (try! (as-contract (stx-transfer? (get pending-balance earnings) tx-sender contract-owner)))
    
    ;; Update platform earnings record
    (map-set platform-earnings
      { id: u0 }
      {
        total-fees: (get total-fees earnings),
        total-withdrawn: (+ (get total-withdrawn earnings) (get pending-balance earnings)),
        pending-balance: u0
      }
    )
    
    (ok (get pending-balance earnings))
  )
)

;; Update work status (creator only)
(define-public (update-work-status (work-id uint) (is-active bool))
  (let 
    (
      (work (unwrap! (get-creative-work work-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator work)) err-unauthorized)
    
    (map-set creative-works
      { work-id: work-id }
      (merge work { is-active: is-active })
    )
    
    (ok true)
  )
)

;; Private functions

;; Distribute royalties to all recipients
(define-private (distribute-royalties (work-id uint) (total-amount uint))
  (let 
    (
      (work (unwrap! (get-creative-work work-id) err-not-found))
      (creator-royalty (unwrap! (get-work-royalty work-id (get creator work)) err-not-found))
      (creator-amount (calculate-royalty-amount total-amount (get percentage creator-royalty)))
    )
    ;; Distribute to creator (primary recipient)
    (update-recipient-earnings (get creator work) creator-amount)
    
    (ok true)
  )
)

;; Update recipient earnings
(define-private (update-recipient-earnings (recipient principal) (amount uint))
  (let 
    (
      (current-earnings (default-to 
        { total-earned: u0, total-withdrawn: u0, pending-balance: u0 }
        (get-royalty-earnings recipient)
      ))
    )
    (map-set royalty-earnings
      { recipient: recipient }
      {
        total-earned: (+ (get total-earned current-earnings) amount),
        total-withdrawn: (get total-withdrawn current-earnings),
        pending-balance: (+ (get pending-balance current-earnings) amount)
      }
    )
  )
)

;; Update work statistics
(define-private (update-work-statistics (work-id uint) (sale-price uint))
  (let 
    (
      (stats (default-to 
        { total-revenue: u0, total-royalties-paid: u0, unique-buyers: u0, average-sale-price: u0 }
        (get-work-statistics work-id)
      ))
      (new-buyer-count (+ (get unique-buyers stats) u1))
      (new-total-revenue (+ (get total-revenue stats) sale-price))
    )
    (map-set work-statistics
      { work-id: work-id }
      {
        total-revenue: new-total-revenue,
        total-royalties-paid: (get total-royalties-paid stats),
        unique-buyers: new-buyer-count,
        average-sale-price: (/ new-total-revenue new-buyer-count)
      }
    )
  )
)

;; Admin functions

;; Set platform fee percentage (owner only)
(define-public (set-platform-fee-percentage (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-percentage) ;; Max 10% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Set minimum work price (owner only)
(define-public (set-min-work-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-price u0) err-invalid-price)
    (var-set min-work-price new-price)
    (ok true)
  )
)

;; Emergency pause work (owner only)
(define-public (emergency-pause-work (work-id uint))
  (let 
    (
      (work (unwrap! (get-creative-work work-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set creative-works
      { work-id: work-id }
      (merge work { is-active: false })
    )
    
    (ok true)
  )
)