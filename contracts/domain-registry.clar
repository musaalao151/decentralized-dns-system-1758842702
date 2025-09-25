;; Decentralized DNS System Contract
;; Manage domain registration, DNS records, and decentralized name resolution

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u402))
(define-constant ERR-INVALID-INPUT (err u403))
(define-constant ERR-ALREADY-EXISTS (err u404))
(define-constant ERR-EXPIRED (err u405))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u406))

;; Data Variables
(define-data-var total-domains uint u0)
(define-data-var registration-fee uint u1000000)
(define-data-var renewal-fee uint u500000)

;; Data Maps
(define-map domains
  { domain-name: (string-ascii 100) }
  {
    owner: principal,
    registration-date: uint,
    expiry-date: uint,
    resolver: (optional principal),
    active: bool
  }
)

(define-map dns-records
  { domain-name: (string-ascii 100), record-type: (string-ascii 10) }
  {
    value: (string-ascii 200),
    ttl: uint,
    last-updated: uint,
    updater: principal
  }
)

(define-map subdomains
  { parent-domain: (string-ascii 100), subdomain: (string-ascii 50) }
  {
    owner: principal,
    target: (string-ascii 200),
    created-at: uint
  }
)

(define-map domain-metadata
  { domain-name: (string-ascii 100) }
  {
    description: (string-ascii 500),
    keywords: (string-ascii 200),
    contact: (string-ascii 100)
  }
)

;; Public Functions
(define-public (register-domain (domain-name (string-ascii 100)) (years uint))
  (let ((payment-amount (* (var-get registration-fee) years)))
    (asserts! (> (len domain-name) u0) ERR-INVALID-INPUT)
    (asserts! (and (>= years u1) (<= years u10)) ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? domains { domain-name: domain-name })) ERR-ALREADY-EXISTS)
    
    (map-set domains
      { domain-name: domain-name }
      {
        owner: tx-sender,
        registration-date: stacks-block-height,
        expiry-date: (+ stacks-block-height (* years u52560)),
        resolver: none,
        active: true
      }
    )
    
    (var-set total-domains (+ (var-get total-domains) u1))
    (ok domain-name)
  )
)

(define-public (renew-domain (domain-name (string-ascii 100)) (years uint))
  (let (
    (domain-data (unwrap! (map-get? domains { domain-name: domain-name }) ERR-NOT-FOUND))
    (payment-amount (* (var-get renewal-fee) years))
  )
    (asserts! (is-eq tx-sender (get owner domain-data)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= years u1) (<= years u10)) ERR-INVALID-INPUT)
    
    (map-set domains
      { domain-name: domain-name }
      (merge domain-data { expiry-date: (+ (get expiry-date domain-data) (* years u52560)) })
    )
    
    (ok true)
  )
)

(define-public (set-dns-record (domain-name (string-ascii 100)) (record-type (string-ascii 10)) (value (string-ascii 200)) (ttl uint))
  (let ((domain-data (unwrap! (map-get? domains { domain-name: domain-name }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner domain-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get active domain-data) ERR-EXPIRED)
    (asserts! (> (get expiry-date domain-data) stacks-block-height) ERR-EXPIRED)
    
    (map-set dns-records
      { domain-name: domain-name, record-type: record-type }
      {
        value: value,
        ttl: ttl,
        last-updated: stacks-block-height,
        updater: tx-sender
      }
    )
    
    (ok true)
  )
)

(define-public (create-subdomain (parent-domain (string-ascii 100)) (subdomain (string-ascii 50)) (target (string-ascii 200)))
  (let ((domain-data (unwrap! (map-get? domains { domain-name: parent-domain }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner domain-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get active domain-data) ERR-EXPIRED)
    (asserts! (is-none (map-get? subdomains { parent-domain: parent-domain, subdomain: subdomain })) ERR-ALREADY-EXISTS)
    
    (map-set subdomains
      { parent-domain: parent-domain, subdomain: subdomain }
      {
        owner: tx-sender,
        target: target,
        created-at: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (transfer-domain (domain-name (string-ascii 100)) (new-owner principal))
  (let ((domain-data (unwrap! (map-get? domains { domain-name: domain-name }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner domain-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get active domain-data) ERR-EXPIRED)
    
    (map-set domains
      { domain-name: domain-name }
      (merge domain-data { owner: new-owner })
    )
    
    (ok true)
  )
)

(define-public (set-domain-metadata (domain-name (string-ascii 100)) (description (string-ascii 500)) (keywords (string-ascii 200)) (contact (string-ascii 100)))
  (let ((domain-data (unwrap! (map-get? domains { domain-name: domain-name }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner domain-data)) ERR-NOT-AUTHORIZED)
    
    (map-set domain-metadata
      { domain-name: domain-name }
      {
        description: description,
        keywords: keywords,
        contact: contact
      }
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-domain (domain-name (string-ascii 100)))
  (map-get? domains { domain-name: domain-name })
)

(define-read-only (get-dns-record (domain-name (string-ascii 100)) (record-type (string-ascii 10)))
  (map-get? dns-records { domain-name: domain-name, record-type: record-type })
)

(define-read-only (get-subdomain (parent-domain (string-ascii 100)) (subdomain (string-ascii 50)))
  (map-get? subdomains { parent-domain: parent-domain, subdomain: subdomain })
)

(define-read-only (get-domain-metadata (domain-name (string-ascii 100)))
  (map-get? domain-metadata { domain-name: domain-name })
)

(define-read-only (is-domain-active (domain-name (string-ascii 100)))
  (match (map-get? domains { domain-name: domain-name })
    domain-data
    (and (get active domain-data)
         (> (get expiry-date domain-data) stacks-block-height))
    false
  )
)

(define-read-only (resolve-domain (domain-name (string-ascii 100)) (record-type (string-ascii 10)))
  (if (is-domain-active domain-name)
    (match (map-get? dns-records { domain-name: domain-name, record-type: record-type })
      record-data (some (get value record-data))
      none)
    none
  )
)

(define-read-only (get-system-stats)
  {
    total-domains: (var-get total-domains),
    registration-fee: (var-get registration-fee),
    renewal-fee: (var-get renewal-fee)
  }
)
