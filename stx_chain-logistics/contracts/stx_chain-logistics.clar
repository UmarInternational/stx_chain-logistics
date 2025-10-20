;; ChainTrace Logistics Tracking Smart Contract

;; Constants
(define-constant STATUS-INITIATED u0)
(define-constant STATUS-MANUFACTURING u1)
(define-constant STATUS-SHIPPING u2)
(define-constant STATUS-ARRIVED u3)
(define-constant STATUS-FINALIZED u4)

(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INVALID-STATUS-CHANGE (err u101))
(define-constant ERR-ITEM-NOT-FOUND (err u102))
(define-constant ERR-INVALID-PARAMETER (err u103))
(define-constant ERR-LOCATION-EXCEEDS-LIMIT (err u104))
(define-constant ERR-INVALID-TIME (err u105))
(define-constant ERR-INVALID-ITEM-ID (err u106))

;; Data Maps
(define-map items 
  {item-id: uint} 
  {
    holder: principal,
    current-status: uint,
    current-position: (string-utf8 100),
    producer: principal,
    initiated-at: uint,
    modified-at: uint
  }
)

(define-map item-holder-history 
  {item-id: uint, holder-index: uint} 
  principal
)

;; Data Variables
(define-data-var total-items uint u0)
(define-data-var total-holder-changes uint u0)

;; Private Functions

;; Input validation functions
(define-private (is-valid-item-id (item-id uint))
  (< item-id (var-get total-items))
)

(define-private (is-valid-position (position (string-utf8 100)))
  (and 
    (> (len position) u0) 
    (<= (len position) u100)
  )
)

(define-private (is-valid-time (time uint))
  (and 
    (> time u0) 
    (<= time u4102444800)  ;; Max timestamp: 2100-01-01
  )
)

;; Public Functions

;; Create a new item in the logistics chain
(define-public (register-item 
  (item-id uint) 
  (starting-position (string-utf8 100))
  (current-time uint)
)
  (begin
    ;; Validate inputs
    (asserts! (is-eq item-id (var-get total-items)) ERR-INVALID-ITEM-ID)
    (asserts! (is-valid-position starting-position) ERR-LOCATION-EXCEEDS-LIMIT)
    (asserts! (is-valid-time current-time) ERR-INVALID-TIME)
    
    ;; Ensure item doesn't already exist
    (asserts! (is-none (map-get? items {item-id: item-id})) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Create item entry
    (map-set items 
      {item-id: item-id}
      {
        holder: tx-sender,
        current-status: STATUS-INITIATED,
        current-position: starting-position,
        producer: tx-sender,
        initiated-at: current-time,
        modified-at: current-time
      }
    )
    
    ;; Set initial holder history
    (map-set item-holder-history 
      {item-id: item-id, holder-index: u0} 
      tx-sender
    )
    
    ;; Increment total items
    (var-set total-items (+ (var-get total-items) u1))
    
    (ok true)
  )
)

;; Update item status and position
(define-public (update-item-tracking 
  (item-id uint) 
  (next-status uint)
  (next-position (string-utf8 100))
  (current-time uint)
)
  (let 
    (
      (item (unwrap! 
        (map-get? items {item-id: item-id}) 
        ERR-ITEM-NOT-FOUND
      ))
      (current-status (get current-status item))
    )
    ;; Validate inputs
    (asserts! (is-valid-item-id item-id) ERR-INVALID-ITEM-ID)
    (asserts! (is-valid-position next-position) ERR-LOCATION-EXCEEDS-LIMIT)
    (asserts! (is-valid-time current-time) ERR-INVALID-TIME)
    
    ;; Validate status transition
    (asserts! 
      (or 
        (is-eq next-status (+ current-status u1)) 
        (is-eq next-status current-status)
      ) 
      ERR-INVALID-STATUS-CHANGE
    )
    
    ;; Update item details
    (map-set items 
      {item-id: item-id}
      (merge item {
        current-status: next-status,
        current-position: next-position,
        modified-at: current-time
      })
    )
    
    (ok true)
  )
)

;; Transfer item holder
(define-public (transfer-item 
  (item-id uint) 
  (next-holder principal)
  (current-time uint)
)
  (let 
    (
      (item (unwrap! 
        (map-get? items {item-id: item-id}) 
        ERR-ITEM-NOT-FOUND
      ))
      (current-holder (get holder item))
    )
    ;; Validate inputs
    (asserts! (is-valid-item-id item-id) ERR-INVALID-ITEM-ID)
    (asserts! (is-some (some next-holder)) ERR-INVALID-PARAMETER)
    (asserts! (is-valid-time current-time) ERR-INVALID-TIME)
    
    ;; Ensure only current holder can transfer
    (asserts! (is-eq tx-sender current-holder) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Update holder
    (map-set items 
      {item-id: item-id}
      (merge item {
        holder: next-holder,
        modified-at: current-time
      })
    )
    
    ;; Track holder history
    (map-set item-holder-history 
      {
        item-id: item-id, 
        holder-index: (var-get total-holder-changes)
      } 
      next-holder
    )
    
    ;; Increment holder changes
    (var-set total-holder-changes 
      (+ (var-get total-holder-changes) u1)
    )
    
    (ok true)
  )
)

;; Read-only Functions

;; Read item details
(define-read-only (get-item-details (item-id uint))
  (map-get? items {item-id: item-id})
)

;; Get total number of items
(define-read-only (get-total-items)
  (var-get total-items)
)