;; Royalty Payment Distributor Smart Contract
;; Manages patent licenses, tracks usage, calculates royalties, handles disputes, and distributes to inventors

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-percentage (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-invalid-status (err u106))
(define-constant err-dispute-exists (err u107))

;; Data Variables
(define-data-var patent-nonce uint u0)
(define-data-var license-nonce uint u0)
(define-data-var dispute-nonce uint u0)

;; Patent Status
(define-constant status-active u1)
(define-constant status-inactive u2)
(define-constant status-disputed u3)

;; Dispute Status
(define-constant dispute-pending u1)
(define-constant dispute-resolved u2)
(define-constant dispute-rejected u3)

;; Data Maps

;; Patent Registry
(define-map patents
  { patent-id: uint }
  {
    owner: principal,
    title: (string-ascii 100),
    status: uint,
    royalty-rate: uint, ;; basis points (1/100 of a percent)
    total-usage: uint,
    total-royalties: uint,
    created-at: uint
  }
)

;; Inventor Shares - allows multiple inventors per patent
(define-map inventor-shares
  { patent-id: uint, inventor: principal }
  { share-percentage: uint } ;; out of 10000 (100.00%)
)

;; Track all inventors for a patent
(define-map patent-inventors
  { patent-id: uint, index: uint }
  { inventor: principal }
)

(define-map patent-inventor-count
  { patent-id: uint }
  { count: uint }
)

;; Licenses issued to companies/users
(define-map licenses
  { license-id: uint }
  {
    patent-id: uint,
    licensee: principal,
    usage-count: uint,
    total-paid: uint,
    active: bool,
    issued-at: uint
  }
)

;; License lookup by patent and licensee
(define-map licensee-patents
  { patent-id: uint, licensee: principal }
  { license-id: uint }
)

;; Disputes
(define-map disputes
  { dispute-id: uint }
  {
    patent-id: uint,
    filed-by: principal,
    description: (string-ascii 500),
    status: uint,
    filed-at: uint,
    resolved-at: (optional uint)
  }
)

;; Inventor pending withdrawals
(define-map pending-royalties
  { inventor: principal }
  { amount: uint }
)

;; Read-only functions

(define-read-only (get-patent (patent-id uint))
  (map-get? patents { patent-id: patent-id })
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-inventor-share (patent-id uint) (inventor principal))
  (map-get? inventor-shares { patent-id: patent-id, inventor: inventor })
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

(define-read-only (get-pending-royalties (inventor principal))
  (default-to { amount: u0 } (map-get? pending-royalties { inventor: inventor }))
)

(define-read-only (get-patent-nonce)
  (var-get patent-nonce)
)

(define-read-only (get-license-nonce)
  (var-get license-nonce)
)

(define-read-only (get-licensee-license (patent-id uint) (licensee principal))
  (map-get? licensee-patents { patent-id: patent-id, licensee: licensee })
)

;; Public functions

;; Register a new patent with inventors and their shares
(define-public (register-patent 
    (title (string-ascii 100))
    (royalty-rate uint)
    (inventors (list 10 { inventor: principal, share: uint }))
  )
  (let
    (
      (new-patent-id (+ (var-get patent-nonce) u1))
      (total-shares (fold + (map get-share inventors) u0))
    )
    ;; Validate total shares equal 10000 (100%)
    (asserts! (is-eq total-shares u10000) err-invalid-percentage)
    
    ;; Create patent
    (map-set patents
      { patent-id: new-patent-id }
      {
        owner: tx-sender,
        title: title,
        status: status-active,
        royalty-rate: royalty-rate,
        total-usage: u0,
        total-royalties: u0,
        created-at: block-height
      }
    )
    
    ;; Register all inventors and their shares
    (fold register-inventor-for-patent inventors new-patent-id)
    
    ;; Update nonce
    (var-set patent-nonce new-patent-id)
    (ok new-patent-id)
  )
)

;; Helper to get share from inventor data
(define-private (get-share (inventor-data { inventor: principal, share: uint }))
  (get share inventor-data)
)

;; Register inventor share for a patent (used with fold)
(define-private (register-inventor-for-patent (inventor-data { inventor: principal, share: uint }) (patent-id uint))
  (begin
    (map-set inventor-shares
      { patent-id: patent-id, inventor: (get inventor inventor-data) }
      { share-percentage: (get share inventor-data) }
    )
    patent-id
  )
)

;; Issue a license to a licensee
(define-public (issue-license (patent-id uint) (licensee principal))
  (let
    (
      (patent (unwrap! (map-get? patents { patent-id: patent-id }) err-not-found))
      (new-license-id (+ (var-get license-nonce) u1))
    )
    ;; Only patent owner can issue licenses
    (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
    
    ;; Check patent is active
    (asserts! (is-eq (get status patent) status-active) err-invalid-status)
    
    ;; Check license doesn't already exist
    (asserts! (is-none (map-get? licensee-patents { patent-id: patent-id, licensee: licensee })) err-already-exists)
    
    ;; Create license
    (map-set licenses
      { license-id: new-license-id }
      {
        patent-id: patent-id,
        licensee: licensee,
        usage-count: u0,
        total-paid: u0,
        active: true,
        issued-at: block-height
      }
    )
    
    ;; Create lookup
    (map-set licensee-patents
      { patent-id: patent-id, licensee: licensee }
      { license-id: new-license-id }
    )
    
    (var-set license-nonce new-license-id)
    (ok new-license-id)
  )
)

;; Report usage and pay royalties
(define-public (report-usage (license-id uint) (usage-count uint))
  (let
    (
      (license (unwrap! (map-get? licenses { license-id: license-id }) err-not-found))
      (patent (unwrap! (map-get? patents { patent-id: (get patent-id license) }) err-not-found))
      (royalty-amount (* usage-count (get royalty-rate patent)))
    )
    ;; Only licensee can report usage
    (asserts! (is-eq tx-sender (get licensee license)) err-unauthorized)
    
    ;; Check license is active
    (asserts! (get active license) err-invalid-status)
    
    ;; Transfer royalty payment
    (try! (stx-transfer? royalty-amount tx-sender (as-contract tx-sender)))
    
    ;; Update license
    (map-set licenses
      { license-id: license-id }
      (merge license {
        usage-count: (+ (get usage-count license) usage-count),
        total-paid: (+ (get total-paid license) royalty-amount)
      })
    )
    
    ;; Update patent totals
    (map-set patents
      { patent-id: (get patent-id license) }
      (merge patent {
        total-usage: (+ (get total-usage patent) usage-count),
        total-royalties: (+ (get total-royalties patent) royalty-amount)
      })
    )
    
    (ok royalty-amount)
  )
)

;; Distribute royalties to an inventor
(define-public (distribute-royalties (patent-id uint) (inventor principal))
  (let
    (
      (patent (unwrap! (map-get? patents { patent-id: patent-id }) err-not-found))
      (share-data (unwrap! (map-get? inventor-shares { patent-id: patent-id, inventor: inventor }) err-not-found))
      (inventor-amount (/ (* (get total-royalties patent) (get share-percentage share-data)) u10000))
    )
    ;; Transfer royalties to inventor
    (try! (as-contract (stx-transfer? inventor-amount tx-sender inventor)))
    
    ;; Reset patent royalties after distribution
    (map-set patents
      { patent-id: patent-id }
      (merge patent { total-royalties: u0 })
    )
    
    (ok inventor-amount)
  )
)

;; File a dispute
(define-public (file-dispute (patent-id uint) (description (string-ascii 500)))
  (let
    (
      (patent (unwrap! (map-get? patents { patent-id: patent-id }) err-not-found))
      (new-dispute-id (+ (var-get dispute-nonce) u1))
    )
    ;; Create dispute
    (map-set disputes
      { dispute-id: new-dispute-id }
      {
        patent-id: patent-id,
        filed-by: tx-sender,
        description: description,
        status: dispute-pending,
        filed-at: block-height,
        resolved-at: none
      }
    )
    
    ;; Mark patent as disputed
    (map-set patents
      { patent-id: patent-id }
      (merge patent { status: status-disputed })
    )
    
    (var-set dispute-nonce new-dispute-id)
    (ok new-dispute-id)
  )
)

;; Resolve dispute (owner only)
(define-public (resolve-dispute (dispute-id uint) (resolution uint))
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) err-not-found))
      (patent (unwrap! (map-get? patents { patent-id: (get patent-id dispute) }) err-not-found))
    )
    ;; Only contract owner can resolve disputes
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    ;; Update dispute
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute {
        status: resolution,
        resolved-at: (some block-height)
      })
    )
    
    ;; Reactivate patent if dispute resolved
    (if (is-eq resolution dispute-resolved)
      (map-set patents
        { patent-id: (get patent-id dispute) }
        (merge patent { status: status-active })
      )
      true
    )
    
    (ok true)
  )
)

;; Deactivate patent (owner only)
(define-public (deactivate-patent (patent-id uint))
  (let
    (
      (patent (unwrap! (map-get? patents { patent-id: patent-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
    
    (map-set patents
      { patent-id: patent-id }
      (merge patent { status: status-inactive })
    )
    
    (ok true)
  )
)

;; Revoke license (patent owner only)
(define-public (revoke-license (license-id uint))
  (let
    (
      (license (unwrap! (map-get? licenses { license-id: license-id }) err-not-found))
      (patent (unwrap! (map-get? patents { patent-id: (get patent-id license) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
    
    (map-set licenses
      { license-id: license-id }
      (merge license { active: false })
    )
    
    (ok true)
  )
)


;; title: royalty-payment-distributor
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

