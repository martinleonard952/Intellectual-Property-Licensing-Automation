;; Intellectual Property Licensing Automation System
;; A smart contract to manage IP registration, licensing, and royalty distribution

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_INSUFFICIENT_FUNDS (err u102))
(define-constant ERR_IP_NOT_FOUND (err u103))
(define-constant ERR_LICENSE_NOT_FOUND (err u104))
(define-constant ERR_LICENSE_EXPIRED (err u105))
(define-constant ERR_IP_ALREADY_EXISTS (err u106))
(define-constant ERR_INVALID_DURATION (err u107))
(define-constant ERR_INVALID_ROYALTY_RATE (err u108))
(define-constant ERR_LICENSE_ALREADY_EXISTS (err u109))

;; Data Variables
(define-data-var next-ip-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var total-royalties-collected uint u0)
(define-data-var sequence-counter uint u0)

;; Data Maps
(define-map intellectual-properties
  { ip-id: uint }
  {
    title: (string-ascii 128),
    description: (string-ascii 256),
    ip-type: (string-ascii 32), ;; "patent", "trademark", "copyright", "trade-secret"
    owner: principal,
    registration-hash: (string-ascii 64), ;; Hash of IP documentation
    royalty-rate: uint, ;; Percentage * 100 (e.g., 500 = 5%)
    base-license-fee: uint,
    active: bool,
    created-sequence: uint,
    total-licenses-issued: uint,
    total-royalties-earned: uint
  }
)

(define-map licenses
  { license-id: uint }
  {
    ip-id: uint,
    licensee: principal,
    license-type: (string-ascii 32), ;; "exclusive", "non-exclusive", "limited"
    license-fee: uint,
    royalty-rate: uint,
    duration-blocks: uint, ;; License duration in sequence units
    start-sequence: uint,
    end-sequence: uint,
    usage-limit: (optional uint), ;; Optional usage limit
    current-usage: uint,
    active: bool,
    auto-renew: bool
  }
)

(define-map ip-usage-logs
  { ip-id: uint, licensee: principal, usage-sequence: uint }
  {
    usage-type: (string-ascii 64),
    usage-amount: uint,
    royalty-due: uint,
    paid: bool
  }
)

(define-map royalty-balances
  { owner: principal }
  { balance: uint }
)

(define-map license-agreements
  { ip-id: uint, licensee: principal }
  {
    license-id: uint,
    terms-hash: (string-ascii 64),
    signed-sequence: uint
  }
)

;; Public Functions

;; Register new intellectual property
(define-public (register-ip 
  (title (string-ascii 128))
  (description (string-ascii 256))
  (ip-type (string-ascii 32))
  (registration-hash (string-ascii 64))
  (royalty-rate uint)
  (base-license-fee uint)
)
  (let ((ip-id (var-get next-ip-id))
        (current-sequence (increment-sequence)))
    
    (asserts! (<= royalty-rate u10000) ERR_INVALID_ROYALTY_RATE) ;; Max 100%
    (asserts! (> base-license-fee u0) ERR_INVALID_AMOUNT)
    
    ;; Check if IP hash already exists (prevent duplicate registrations)
    (asserts! (is-none (get-ip-by-hash registration-hash)) ERR_IP_ALREADY_EXISTS)
    
    (map-set intellectual-properties
      { ip-id: ip-id }
      {
        title: title,
        description: description,
        ip-type: ip-type,
        owner: tx-sender,
        registration-hash: registration-hash,
        royalty-rate: royalty-rate,
        base-license-fee: base-license-fee,
        active: true,
        created-sequence: current-sequence,
        total-licenses-issued: u0,
        total-royalties-earned: u0
      }
    )
    
    (var-set next-ip-id (+ ip-id u1))
    (ok ip-id)
  )
)

;; Purchase license for IP
(define-public (purchase-license
  (ip-id uint)
  (license-type (string-ascii 32))
  (duration-blocks uint)
  (usage-limit (optional uint))
  (auto-renew bool)
  (terms-hash (string-ascii 64))
)
  (let ((ip (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
        (license-id (var-get next-license-id))
        (current-sequence (increment-sequence))
        (license-fee (get base-license-fee ip)))
    
    (asserts! (get active ip) ERR_IP_NOT_FOUND)
    (asserts! (> duration-blocks u0) ERR_INVALID_DURATION)
    
    ;; Check if license already exists for this IP and licensee
    (asserts! (is-none (map-get? license-agreements { ip-id: ip-id, licensee: tx-sender })) ERR_LICENSE_ALREADY_EXISTS)
    
    ;; Transfer license fee to IP owner
    (try! (stx-transfer? license-fee tx-sender (get owner ip)))
    
    ;; Create license
    (map-set licenses
      { license-id: license-id }
      {
        ip-id: ip-id,
        licensee: tx-sender,
        license-type: license-type,
        license-fee: license-fee,
        royalty-rate: (get royalty-rate ip),
        duration-blocks: duration-blocks,
        start-sequence: current-sequence,
        end-sequence: (+ current-sequence duration-blocks),
        usage-limit: usage-limit,
        current-usage: u0,
        active: true,
        auto-renew: auto-renew
      }
    )
    
    ;; Create license agreement record
    (map-set license-agreements
      { ip-id: ip-id, licensee: tx-sender }
      {
        license-id: license-id,
        terms-hash: terms-hash,
        signed-sequence: current-sequence
      }
    )
    
    ;; Update IP statistics
    (map-set intellectual-properties
      { ip-id: ip-id }
      (merge ip { total-licenses-issued: (+ (get total-licenses-issued ip) u1) })
    )
    
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

;; Log IP usage and calculate royalties
(define-public (log-usage
  (ip-id uint)
  (usage-type (string-ascii 64))
  (usage-amount uint)
)
  (let ((license-agreement (unwrap! (map-get? license-agreements { ip-id: ip-id, licensee: tx-sender }) ERR_LICENSE_NOT_FOUND))
        (license (unwrap! (map-get? licenses { license-id: (get license-id license-agreement) }) ERR_LICENSE_NOT_FOUND))
        (ip (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
        (current-sequence (increment-sequence))
        (royalty-due (/ (* usage-amount (get royalty-rate license)) u10000)))
    
    ;; Verify license is active and not expired
    (asserts! (get active license) ERR_LICENSE_EXPIRED)
    (asserts! (< current-sequence (get end-sequence license)) ERR_LICENSE_EXPIRED)
    
    ;; Check usage limits if they exist
    (match (get usage-limit license)
      limit (asserts! (<= (+ (get current-usage license) usage-amount) limit) ERR_INVALID_AMOUNT)
      true
    )
    
    ;; Log the usage
    (map-set ip-usage-logs
      { ip-id: ip-id, licensee: tx-sender, usage-sequence: current-sequence }
      {
        usage-type: usage-type,
        usage-amount: usage-amount,
        royalty-due: royalty-due,
        paid: false
      }
    )
    
    ;; Update license usage counter
    (map-set licenses
      { license-id: (get license-id license-agreement) }
      (merge license { current-usage: (+ (get current-usage license) usage-amount) })
    )
    
    (ok { usage-sequence: current-sequence, royalty-due: royalty-due })
  )
)

;; Pay royalties for logged usage
(define-public (pay-royalty
  (ip-id uint)
  (usage-sequence uint)
)
  (let ((usage-log (unwrap! (map-get? ip-usage-logs { ip-id: ip-id, licensee: tx-sender, usage-sequence: usage-sequence }) ERR_LICENSE_NOT_FOUND))
        (ip (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND))
        (royalty-due (get royalty-due usage-log)))
    
    (asserts! (not (get paid usage-log)) ERR_INVALID_AMOUNT) ;; Already paid
    (asserts! (> royalty-due u0) ERR_INVALID_AMOUNT)
    
    ;; Transfer royalty to IP owner
    (try! (stx-transfer? royalty-due tx-sender (get owner ip)))
    
    ;; Mark as paid
    (map-set ip-usage-logs
      { ip-id: ip-id, licensee: tx-sender, usage-sequence: usage-sequence }
      (merge usage-log { paid: true })
    )
    
    ;; Update IP owner's royalty balance
    (let ((current-balance (default-to u0 (get balance (map-get? royalty-balances { owner: (get owner ip) })))))
      (map-set royalty-balances
        { owner: (get owner ip) }
        { balance: (+ current-balance royalty-due) }
      )
    )
    
    ;; Update IP total royalties
    (map-set intellectual-properties
      { ip-id: ip-id }
      (merge ip { total-royalties-earned: (+ (get total-royalties-earned ip) royalty-due) })
    )
    
    (var-set total-royalties-collected (+ (var-get total-royalties-collected) royalty-due))
    (ok true)
  )
)

;; Renew license (manual or auto-renewal)
(define-public (renew-license (license-id uint) (additional-duration uint))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
        (ip (unwrap! (map-get? intellectual-properties { ip-id: (get ip-id license) }) ERR_IP_NOT_FOUND))
        (current-sequence (increment-sequence))
        (renewal-fee (get base-license-fee ip)))
    
    (asserts! (is-eq tx-sender (get licensee license)) ERR_NOT_AUTHORIZED)
    (asserts! (> additional-duration u0) ERR_INVALID_DURATION)
    
    ;; Transfer renewal fee
    (try! (stx-transfer? renewal-fee tx-sender (get owner ip)))
    
    ;; Update license duration
    (map-set licenses
      { license-id: license-id }
      (merge license { 
        end-sequence: (+ (get end-sequence license) additional-duration),
        active: true
      })
    )
    
    (ok true)
  )
)

;; Transfer IP ownership
(define-public (transfer-ip-ownership (ip-id uint) (new-owner principal))
  (let ((ip (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND)))
    
    (asserts! (is-eq tx-sender (get owner ip)) ERR_NOT_AUTHORIZED)
    
    (map-set intellectual-properties
      { ip-id: ip-id }
      (merge ip { owner: new-owner })
    )
    
    (ok true)
  )
)

;; Revoke license (IP owner only)
(define-public (revoke-license (license-id uint))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
        (ip (unwrap! (map-get? intellectual-properties { ip-id: (get ip-id license) }) ERR_IP_NOT_FOUND)))
    
    (asserts! (is-eq tx-sender (get owner ip)) ERR_NOT_AUTHORIZED)
    
    (map-set licenses
      { license-id: license-id }
      (merge license { active: false })
    )
    
    (ok true)
  )
)

;; Update IP details (owner only)
(define-public (update-ip-details 
  (ip-id uint)
  (new-royalty-rate uint)
  (new-base-fee uint)
  (active bool)
)
  (let ((ip (unwrap! (map-get? intellectual-properties { ip-id: ip-id }) ERR_IP_NOT_FOUND)))
    
    (asserts! (is-eq tx-sender (get owner ip)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-royalty-rate u10000) ERR_INVALID_ROYALTY_RATE)
    (asserts! (> new-base-fee u0) ERR_INVALID_AMOUNT)
    
    (map-set intellectual-properties
      { ip-id: ip-id }
      (merge ip {
        royalty-rate: new-royalty-rate,
        base-license-fee: new-base-fee,
        active: active
      })
    )
    
    (ok true)
  )
)

;; Private Functions

;; Increment sequence counter
(define-private (increment-sequence)
  (let ((current-seq (var-get sequence-counter)))
    (var-set sequence-counter (+ current-seq u1))
    (+ current-seq u1)
  )
)

;; Find IP by registration hash - simplified approach
(define-private (get-ip-by-hash (target-hash (string-ascii 64)))
  (let ((check-1 (check-ip-hash-at-id target-hash u1))
        (check-2 (if (is-some check-1) check-1 (check-ip-hash-at-id target-hash u2)))
        (check-3 (if (is-some check-2) check-2 (check-ip-hash-at-id target-hash u3)))
        (check-4 (if (is-some check-3) check-3 (check-ip-hash-at-id target-hash u4)))
        (check-5 (if (is-some check-4) check-4 (check-ip-hash-at-id target-hash u5)))
        (check-6 (if (is-some check-5) check-5 (check-ip-hash-at-id target-hash u6)))
        (check-7 (if (is-some check-6) check-6 (check-ip-hash-at-id target-hash u7)))
        (check-8 (if (is-some check-7) check-7 (check-ip-hash-at-id target-hash u8)))
        (check-9 (if (is-some check-8) check-8 (check-ip-hash-at-id target-hash u9)))
        (check-10 (if (is-some check-9) check-9 (check-ip-hash-at-id target-hash u10))))
    check-10
  )
)

(define-private (check-ip-hash-at-id (target-hash (string-ascii 64)) (ip-id uint))
  (match (map-get? intellectual-properties { ip-id: ip-id })
    ip (if (is-eq (get registration-hash ip) target-hash) (some ip-id) none)
    none
  )
)

;; Read-only Functions

;; Get IP details
(define-read-only (get-ip (ip-id uint))
  (map-get? intellectual-properties { ip-id: ip-id })
)

;; Get license details
(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

;; Get license by IP and licensee
(define-read-only (get-license-agreement (ip-id uint) (licensee principal))
  (map-get? license-agreements { ip-id: ip-id, licensee: licensee })
)

;; Get usage log
(define-read-only (get-usage-log (ip-id uint) (licensee principal) (usage-sequence uint))
  (map-get? ip-usage-logs { ip-id: ip-id, licensee: licensee, usage-sequence: usage-sequence })
)

;; Get royalty balance for owner
(define-read-only (get-royalty-balance (owner principal))
  (default-to u0 (get balance (map-get? royalty-balances { owner: owner })))
)

;; Check if license is valid and active
(define-read-only (is-license-valid (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    license (and 
              (get active license)
              (< (var-get sequence-counter) (get end-sequence license))
            )
    false
  )
)

;; Get IP statistics
(define-read-only (get-ip-stats (ip-id uint))
  (match (map-get? intellectual-properties { ip-id: ip-id })
    ip (some {
      total-licenses: (get total-licenses-issued ip),
      total-royalties: (get total-royalties-earned ip),
      active: (get active ip)
    })
    none
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-ips: (- (var-get next-ip-id) u1),
    total-licenses: (- (var-get next-license-id) u1),
    total-royalties-collected: (var-get total-royalties-collected),
    current-sequence: (var-get sequence-counter)
  }
)

;; Get next IP ID
(define-read-only (get-next-ip-id)
  (var-get next-ip-id)
)

;; Get next license ID
(define-read-only (get-next-license-id)
  (var-get next-license-id)
)

;; Get current sequence
(define-read-only (get-current-sequence)
  (var-get sequence-counter)
)