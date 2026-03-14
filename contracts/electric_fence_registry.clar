;; title: electric_fence_registry
;; version: 1.0.0
;; summary: Smart contract for Electric Fence Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

;; Data structures
(define-map fences
  { fence-id: uint }
  { owner: principal, location: (string-ascii 100), voltage: uint, status: (string-ascii 20), created-at: uint, inspected-at: uint })

(define-map fence-inspections
  { fence-id: uint, inspection-id: uint }
  { inspector: principal, voltage-reading: uint, safety-compliant: bool, notes: (string-ascii 256), timestamp: uint })

(define-data-var next-fence-id uint u0)
(define-data-var total-inspections uint u0)

;; Register a new electric fence
(define-public (register-fence (location (string-ascii 100)) (voltage uint))
  (let ((fence-id (var-get next-fence-id)))
    (if (> voltage u0)
      (begin
        (map-set fences
          { fence-id: fence-id }
          { owner: tx-sender, location: location, voltage: voltage, status: "active", created-at: burn-block-height, inspected-at: u0 })
        (var-set next-fence-id (+ fence-id u1))
        (ok fence-id))
      (err ERR-INVALID-INPUT))))

;; Update fence status
(define-public (update-fence-status (fence-id uint) (new-status (string-ascii 20)))
  (let ((fence (map-get? fences { fence-id: fence-id })))
    (match fence
      fence-data
        (if (is-eq (get owner fence-data) tx-sender)
          (begin
            (map-set fences
              { fence-id: fence-id }
              (merge fence-data { status: new-status }))
            (ok true))
          (err ERR-UNAUTHORIZED))
      (err ERR-NOT-FOUND))))

;; Record inspection result
(define-public (record-inspection (fence-id uint) (voltage-reading uint) (compliant bool) (notes (string-ascii 256)))
  (let ((fence (map-get? fences { fence-id: fence-id }))
        (inspection-id (var-get total-inspections)))
    (match fence
      fence-data
        (begin
          (map-set fence-inspections
            { fence-id: fence-id, inspection-id: inspection-id }
            { inspector: tx-sender, voltage-reading: voltage-reading, safety-compliant: compliant, notes: notes, timestamp: burn-block-height })
          (map-set fences
            { fence-id: fence-id }
            (merge fence-data { inspected-at: burn-block-height }))
          (var-set total-inspections (+ inspection-id u1))
          (ok inspection-id))
      (err ERR-NOT-FOUND))))

;; Deactivate fence
(define-public (deactivate-fence (fence-id uint))
  (let ((fence (map-get? fences { fence-id: fence-id })))
    (match fence
      fence-data
        (if (is-eq (get owner fence-data) tx-sender)
          (begin
            (map-set fences
              { fence-id: fence-id }
              (merge fence-data { status: "inactive" }))
            (ok true))
          (err ERR-UNAUTHORIZED))
      (err ERR-NOT-FOUND))))

;; Query fence details
(define-read-only (get-fence (fence-id uint))
  (map-get? fences { fence-id: fence-id }))

;; Query inspection history
(define-read-only (get-inspection (fence-id uint) (inspection-id uint))
  (map-get? fence-inspections { fence-id: fence-id, inspection-id: inspection-id }))

;; Query total fences registered
(define-read-only (get-total-fences)
  (ok (var-get next-fence-id)))
