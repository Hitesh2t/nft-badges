;; NFT Achievement Badges Contract
;; A smart contract for awarding NFT certificates as digital badges for achievements
;; Implements SIP-009 NFT standard for Stacks blockchain

;; Define the NFT
(define-non-fungible-token achievement-badge uint)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-invalid-badge-id (err u102))
(define-constant err-badge-already-exists (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-input (err u105))
(define-constant err-collection-full (err u106))

;; Data variables
(define-data-var last-token-id uint u0)
(define-data-var contract-uri (optional (string-utf8 256)) none)

;; Badge metadata structure
(define-map badge-metadata 
  uint 
  {
    title: (string-utf8 64),
    description: (string-utf8 256),
    achievement-type: (string-utf8 32),
    image-uri: (optional (string-utf8 256)),
    awarded-at: uint,
    recipient: principal
  })

;; Achievement types mapping
(define-map achievement-types 
  (string-utf8 32) 
  {
    creator: principal,
    active: bool,
    total-awarded: uint
  })

;; User achievements tracking
(define-map user-badges 
  principal 
  (list 50 uint))

;; Internal function to validate and store badge data
(define-private (store-badge-data 
    (token-id uint)
    (recipient principal)
    (title (string-utf8 64))
    (description (string-utf8 256))
    (achievement-type (string-utf8 32))
    (image-uri (optional (string-utf8 256))))
  (let (
      (current-block stacks-block-height)
      (current-badges (default-to (list) (map-get? user-badges recipient)))
    )
    (begin
      ;; Check collection limit first
      (asserts! (< (len current-badges) u50) err-collection-full)
      
      ;; Store metadata using constants for safety
      (map-set badge-metadata token-id
        {
          title: title,
          description: description,
          achievement-type: achievement-type,
          image-uri: image-uri,
          awarded-at: current-block,
          recipient: recipient
        })
      
      ;; Update statistics safely
      (let (
          (stats-key achievement-type)
          (existing-stats (default-to {creator: contract-owner, active: true, total-awarded: u0}
                                     (map-get? achievement-types achievement-type)))
          (existing-count (get total-awarded existing-stats))
        )
        (map-set achievement-types stats-key
          {
            creator: contract-owner,
            active: true,
            total-awarded: (+ existing-count u1)
          }))
      
      ;; Add to user collection safely
      (match (as-max-len? (append current-badges token-id) u50)
        updated-badges (map-set user-badges recipient updated-badges)
        (asserts! false err-invalid-input))
      
      (ok true))))

;; Function 1: Award Achievement Badge
;; Awards an NFT badge to a recipient for a specific achievement
(define-public (award-achievement-badge 
  (recipient principal)
  (title (string-utf8 64))
  (description (string-utf8 256))
  (achievement-type (string-utf8 32))
  (image-uri (optional (string-utf8 256))))
  (let ((new-token-id (+ (var-get last-token-id) u1)))
    (begin
      ;; Only contract owner can award badges
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      
      ;; Validate all inputs thoroughly
      (asserts! (> (len title) u0) err-invalid-input)
      (asserts! (<= (len title) u64) err-invalid-input)
      (asserts! (> (len description) u0) err-invalid-input)
      (asserts! (<= (len description) u256) err-invalid-input)
      (asserts! (> (len achievement-type) u0) err-invalid-input)
      (asserts! (<= (len achievement-type) u32) err-invalid-input)
      
      ;; Validate image URI if provided
      (match image-uri
        uri (asserts! (<= (len uri) u256) err-invalid-input)
        true)
      
      ;; Validate recipient is not a zero principal (if applicable for your use case)
      ;; Note: In Stacks, all principals are valid, but you might want additional checks
      
      ;; Check collection limit upfront
      (let ((user-badges-count (len (default-to (list) (map-get? user-badges recipient)))))
        (asserts! (< user-badges-count u50) err-collection-full))
      
      ;; Mint the NFT badge
      (try! (nft-mint? achievement-badge new-token-id recipient))
      
      ;; Store all data safely - now with validated inputs
      (try! (store-badge-data new-token-id recipient title description achievement-type image-uri))
      
      ;; Update counter
      (var-set last-token-id new-token-id)
      
      ;; Log event
      (print {event: "badge-awarded", badge-id: new-token-id, recipient: recipient})
      
      (ok new-token-id))))

;; Function 2: Get Badge Details
;; Retrieves comprehensive information about a specific badge
(define-read-only (get-badge-details (badge-id uint))
  (let ((metadata (map-get? badge-metadata badge-id))
        (owner (nft-get-owner? achievement-badge badge-id)))
    (match metadata
      badge-info 
        (ok {
          badge-id: badge-id,
          current-owner: owner,
          title: (get title badge-info),
          description: (get description badge-info),
          achievement-type: (get achievement-type badge-info),
          image-uri: (get image-uri badge-info),
          awarded-at: (get awarded-at badge-info),
          original-recipient: (get recipient badge-info),
          is-valid: true
        })
      (err err-invalid-badge-id))))

;; SIP-009 NFT Standard compliance functions
(define-read-only (get-last-token-id)
  (ok (var-get last-token-id)))

(define-read-only (get-token-uri (token-id uint))
  (match (map-get? badge-metadata token-id)
    metadata (get image-uri metadata)
    none))

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? achievement-badge token-id)))

;; Additional helper functions
(define-read-only (get-user-badges (user principal))
  (ok (default-to (list) (map-get? user-badges user))))

(define-read-only (get-achievement-type-stats (achievement-type (string-utf8 32)))
  (ok (map-get? achievement-types achievement-type)))

(define-read-only (get-total-badges)
  (ok (var-get last-token-id)))