;; Museum Exhibition Planning Smart Contract
;; This contract manages museum exhibitions, artifact lending, and visitor tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-not-authorized (err u104))
(define-constant err-exhibition-active (err u105))
(define-constant err-artifact-on-loan (err u106))

;; Data Variables
(define-data-var next-artifact-id uint u1)
(define-data-var next-exhibition-id uint u1)
(define-data-var next-visitor-id uint u1)

;; Data Maps
(define-map artifacts
  uint
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    owner: principal,
    current-location: (string-ascii 100),
    on-loan: bool,
    exhibition-id: (optional uint)
  }
)

(define-map exhibitions
  uint
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    curator: principal,
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20),
    venue: (string-ascii 100),
    visitor-count: uint
  }
)

(define-map exhibition-artifacts
  {exhibition-id: uint, artifact-id: uint}
  bool
)

(define-map visitor-records
  uint
  {
    visitor-address: principal,
    exhibition-id: uint,
    visit-date: uint,
    rating: (optional uint)
  }
)

(define-map institution-permissions
  principal
  bool
)

;; Read-only functions
(define-read-only (get-artifact (artifact-id uint))
  (map-get? artifacts artifact-id)
)

(define-read-only (get-exhibition (exhibition-id uint))
  (map-get? exhibitions exhibition-id)
)

(define-read-only (get-visitor-record (visitor-id uint))
  (map-get? visitor-records visitor-id)
)

(define-read-only (is-artifact-in-exhibition (exhibition-id uint) (artifact-id uint))
  (default-to false (map-get? exhibition-artifacts {exhibition-id: exhibition-id, artifact-id: artifact-id}))
)

(define-read-only (is-authorized-institution (institution principal))
  (default-to false (map-get? institution-permissions institution))
)

(define-read-only (get-next-artifact-id)
  (var-get next-artifact-id)
)

(define-read-only (get-next-exhibition-id)
  (var-get next-exhibition-id)
)

;; Public functions
(define-public (add-artifact (name (string-ascii 100)) (description (string-ascii 500)) (location (string-ascii 100)))
  (let
    (
      (artifact-id (var-get next-artifact-id))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-institution tx-sender)) err-not-authorized)
    (map-set artifacts artifact-id
      {
        name: name,
        description: description,
        owner: tx-sender,
        current-location: location,
        on-loan: false,
        exhibition-id: none
      }
    )
    (var-set next-artifact-id (+ artifact-id u1))
    (ok artifact-id)
  )
)

(define-public (create-exhibition (name (string-ascii 100)) (description (string-ascii 500)) (start-date uint) (end-date uint) (venue (string-ascii 100)))
  (let
    (
      (exhibition-id (var-get next-exhibition-id))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-institution tx-sender)) err-not-authorized)
    (asserts! (> end-date start-date) err-invalid-status)
    (map-set exhibitions exhibition-id
      {
        name: name,
        description: description,
        curator: tx-sender,
        start-date: start-date,
        end-date: end-date,
        status: "planned",
        venue: venue,
        visitor-count: u0
      }
    )
    (var-set next-exhibition-id (+ exhibition-id u1))
    (ok exhibition-id)
  )
)

(define-public (add-artifact-to-exhibition (exhibition-id uint) (artifact-id uint))
  (let
    (
      (exhibition (unwrap! (map-get? exhibitions exhibition-id) err-not-found))
      (artifact (unwrap! (map-get? artifacts artifact-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get curator exhibition)) (is-eq tx-sender (get owner artifact))) err-not-authorized)
    (asserts! (not (get on-loan artifact)) err-artifact-on-loan)
    (asserts! (not (is-eq (get status exhibition) "active")) err-exhibition-active)
    
    ;; Update artifact status
    (map-set artifacts artifact-id
      (merge artifact {
        on-loan: true,
        exhibition-id: (some exhibition-id)
      })
    )
    
    ;; Add to exhibition-artifacts mapping
    (map-set exhibition-artifacts {exhibition-id: exhibition-id, artifact-id: artifact-id} true)
    (ok true)
  )
)

(define-public (start-exhibition (exhibition-id uint))
  (let
    (
      (exhibition (unwrap! (map-get? exhibitions exhibition-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get curator exhibition))) err-not-authorized)
    (asserts! (is-eq (get status exhibition) "planned") err-invalid-status)
    (map-set exhibitions exhibition-id
      (merge exhibition {status: "active"})
    )
    (ok true)
  )
)

(define-public (end-exhibition (exhibition-id uint))
  (let
    (
      (exhibition (unwrap! (map-get? exhibitions exhibition-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get curator exhibition))) err-not-authorized)
    (asserts! (is-eq (get status exhibition) "active") err-invalid-status)
    (map-set exhibitions exhibition-id
      (merge exhibition {status: "ended"})
    )
    (ok true)
  )
)

(define-public (record-visitor (exhibition-id uint) (visit-date uint))
  (let
    (
      (visitor-id (var-get next-visitor-id))
      (exhibition (unwrap! (map-get? exhibitions exhibition-id) err-not-found))
    )
    (asserts! (is-eq (get status exhibition) "active") err-invalid-status)
    (map-set visitor-records visitor-id
      {
        visitor-address: tx-sender,
        exhibition-id: exhibition-id,
        visit-date: visit-date,
        rating: none
      }
    )
    
    ;; Update visitor count
    (map-set exhibitions exhibition-id
      (merge exhibition {
        visitor-count: (+ (get visitor-count exhibition) u1)
      })
    )
    
    (var-set next-visitor-id (+ visitor-id u1))
    (ok visitor-id)
  )
)

(define-public (rate-exhibition (visitor-id uint) (rating uint))
  (let
    (
      (visitor-record (unwrap! (map-get? visitor-records visitor-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get visitor-address visitor-record)) err-not-authorized)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-status)
    (map-set visitor-records visitor-id
      (merge visitor-record {rating: (some rating)})
    )
    (ok true)
  )
)

(define-public (return-artifact (artifact-id uint))
  (let
    (
      (artifact (unwrap! (map-get? artifacts artifact-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get owner artifact))) err-not-authorized)
    (asserts! (get on-loan artifact) err-invalid-status)
    (map-set artifacts artifact-id
      (merge artifact {
        on-loan: false,
        exhibition-id: none
      })
    )
    (ok true)
  )
)

(define-public (authorize-institution (institution principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set institution-permissions institution true)
    (ok true)
  )
)

(define-public (revoke-institution (institution principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-delete institution-permissions institution)
    (ok true)
  )
)


;; title: museum-exhibition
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

