;; Decentralized Seafood Traceability Network
;; Catch to Consumer Contract
;; Traces seafood from catch to consumer with sustainability verification

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-exists (err u104))

;; Batch status constants
(define-constant status-caught u1)
(define-constant status-processed u2)
(define-constant status-distributed u3)
(define-constant status-retail u4)
(define-constant status-sold u5)

(define-data-var vessel-nonce uint u0)
(define-data-var catch-nonce uint u0)
(define-data-var processor-nonce uint u0)
(define-data-var batch-nonce uint u0)

;; Certified vessels
(define-map vessels
  { vessel-id: uint }
  {
    name: (string-ascii 100),
    registration: (string-ascii 50),
    captain: principal,
    certified-sustainable: bool,
    active: bool
  }
)

;; Processing facilities
(define-map processors
  { processor-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    operator: principal,
    certified: bool
  }
)

;; Catch records
(define-map catches
  { catch-id: uint }
  {
    vessel-id: uint,
    species: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    catch-location: (string-ascii 100),
    catch-date: uint,
    fishing-method: (string-ascii 50),
    recorded-by: principal
  }
)

;; Seafood batches (tracking unit)
(define-map batches
  { batch-id: uint }
  {
    catch-id: uint,
    processor-id: (optional uint),
    distributor: (optional principal),
    retailer: (optional principal),
    current-location: (string-ascii 100),
    status: uint,
    processing-date: (optional uint),
    distribution-date: (optional uint),
    retail-date: (optional uint)
  }
)

;; Public functions

(define-public (register-vessel
  (name (string-ascii 100))
  (registration (string-ascii 50))
  (captain principal)
  (certified-sustainable bool))
  (let ((vessel-id (+ (var-get vessel-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set vessels
      { vessel-id: vessel-id }
      {
        name: name,
        registration: registration,
        captain: captain,
        certified-sustainable: certified-sustainable,
        active: true
      }
    )
    (var-set vessel-nonce vessel-id)
    (ok vessel-id)
  )
)

(define-public (register-processor
  (name (string-ascii 100))
  (location (string-ascii 100))
  (operator principal))
  (let ((processor-id (+ (var-get processor-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set processors
      { processor-id: processor-id }
      {
        name: name,
        location: location,
        operator: operator,
        certified: true
      }
    )
    (var-set processor-nonce processor-id)
    (ok processor-id)
  )
)

(define-public (record-catch
  (vessel-id uint)
  (species (string-ascii 50))
  (quantity uint)
  (unit (string-ascii 20))
  (catch-location (string-ascii 100))
  (fishing-method (string-ascii 50)))
  (let
    (
      (catch-id (+ (var-get catch-nonce) u1))
      (vessel (unwrap! (map-get? vessels { vessel-id: vessel-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get captain vessel)) err-not-authorized)
    (asserts! (get active vessel) err-not-authorized)
    (asserts! (> quantity u0) err-invalid-data)
    (map-set catches
      { catch-id: catch-id }
      {
        vessel-id: vessel-id,
        species: species,
        quantity: quantity,
        unit: unit,
        catch-location: catch-location,
        catch-date: stacks-block-height,
        fishing-method: fishing-method,
        recorded-by: tx-sender
      }
    )
    (var-set catch-nonce catch-id)
    (ok catch-id)
  )
)

(define-public (create-batch (catch-id uint) (location (string-ascii 100)))
  (let
    (
      (batch-id (+ (var-get batch-nonce) u1))
      (catch (unwrap! (map-get? catches { catch-id: catch-id }) err-not-found))
      (vessel (unwrap! (map-get? vessels { vessel-id: (get vessel-id catch) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get captain vessel)) err-not-authorized)
    (map-set batches
      { batch-id: batch-id }
      {
        catch-id: catch-id,
        processor-id: none,
        distributor: none,
        retailer: none,
        current-location: location,
        status: status-caught,
        processing-date: none,
        distribution-date: none,
        retail-date: none
      }
    )
    (var-set batch-nonce batch-id)
    (ok batch-id)
  )
)

(define-public (process-batch (batch-id uint) (processor-id uint))
  (let
    (
      (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
      (processor (unwrap! (map-get? processors { processor-id: processor-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get operator processor)) err-not-authorized)
    (asserts! (get certified processor) err-not-authorized)
    (asserts! (is-eq (get status batch) status-caught) err-invalid-data)
    (ok (map-set batches
      { batch-id: batch-id }
      (merge batch {
        processor-id: (some processor-id),
        status: status-processed,
        processing-date: (some stacks-block-height)
      })
    ))
  )
)

(define-public (distribute-batch (batch-id uint) (distributor principal) (location (string-ascii 100)))
  (let
    (
      (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
      (processor-id (unwrap! (get processor-id batch) err-not-found))
      (processor (unwrap! (map-get? processors { processor-id: processor-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get operator processor)) err-not-authorized)
    (asserts! (is-eq (get status batch) status-processed) err-invalid-data)
    (ok (map-set batches
      { batch-id: batch-id }
      (merge batch {
        distributor: (some distributor),
        current-location: location,
        status: status-distributed,
        distribution-date: (some stacks-block-height)
      })
    ))
  )
)

(define-public (receive-at-retail (batch-id uint) (retailer principal))
  (let
    (
      (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (unwrap! (get distributor batch) err-not-found)) err-not-authorized)
    (asserts! (is-eq (get status batch) status-distributed) err-invalid-data)
    (ok (map-set batches
      { batch-id: batch-id }
      (merge batch {
        retailer: (some retailer),
        status: status-retail,
        retail-date: (some stacks-block-height)
      })
    ))
  )
)

(define-public (mark-sold (batch-id uint))
  (let
    (
      (batch (unwrap! (map-get? batches { batch-id: batch-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (unwrap! (get retailer batch) err-not-found)) err-not-authorized)
    (asserts! (is-eq (get status batch) status-retail) err-invalid-data)
    (ok (map-set batches { batch-id: batch-id } (merge batch { status: status-sold })))
  )
)

;; Read-only functions

(define-read-only (get-vessel (vessel-id uint))
  (map-get? vessels { vessel-id: vessel-id })
)

(define-read-only (get-processor (processor-id uint))
  (map-get? processors { processor-id: processor-id })
)

(define-read-only (get-catch (catch-id uint))
  (map-get? catches { catch-id: catch-id })
)

(define-read-only (get-batch (batch-id uint))
  (map-get? batches { batch-id: batch-id })
)

(define-read-only (get-vessel-nonce) (var-get vessel-nonce))
(define-read-only (get-catch-nonce) (var-get catch-nonce))
(define-read-only (get-processor-nonce) (var-get processor-nonce))
(define-read-only (get-batch-nonce) (var-get batch-nonce))

;; title: catch-to-consumer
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

