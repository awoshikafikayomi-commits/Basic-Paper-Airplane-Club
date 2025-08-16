;; airplane-designs.clar
(define-constant err-not-found (err u404))
(define-constant err-unauthorized (err u401))

(define-map airplane-designs
  { design-id: uint }
  {
    name: (string-ascii 50),
    creator: principal,
    instructions: (string-ascii 500),
    difficulty: uint,
    created-at: uint
  }
)

(define-data-var next-design-id uint u1)

(define-public (create-design (name (string-ascii 50)) (instructions (string-ascii 500)) (difficulty uint))
  (let ((design-id (var-get next-design-id)))
    (map-set airplane-designs
      { design-id: design-id }
      {
        name: name,
        creator: tx-sender,
        instructions: instructions,
        difficulty: difficulty,
        created-at: stacks-block-height
      }
    )
    (var-set next-design-id (+ design-id u1))
    (ok design-id)
  )
)

(define-read-only (get-design (design-id uint))
  (map-get? airplane-designs { design-id: design-id })
)

(define-read-only (get-total-designs)
  (- (var-get next-design-id) u1)
)

;; flight-competitions.clar
(define-constant err-invalid-flight (err u400))
(define-constant err-competition-ended (err u403))

(define-map competitions
  { competition-id: uint }
  {
    name: (string-ascii 50),
    start-height: uint,
    end-height: uint,
    creator: principal,
    active: bool
  }
)

(define-map flight-records
  { competition-id: uint, pilot: principal, flight-id: uint }
  {
    design-id: uint,
    distance: uint,
    recorded-at: uint
  }
)

(define-map pilot-stats
  { pilot: principal }
  { total-flights: uint, best-distance: uint, competitions-won: uint }
)

(define-data-var next-competition-id uint u1)
(define-data-var next-flight-id uint u1)

(define-public (create-competition (name (string-ascii 50)) (duration-blocks uint))
  (let ((competition-id (var-get next-competition-id)))
    (map-set competitions
      { competition-id: competition-id }
      {
        name: name,
        start-height: stacks-block-height,
        end-height: (+ stacks-block-height duration-blocks),
        creator: tx-sender,
        active: true
      }
    )
    (var-set next-competition-id (+ competition-id u1))
    (ok competition-id)
  )
)

(define-public (record-flight (competition-id uint) (design-id uint) (distance uint))
  (let (
    (competition (unwrap! (map-get? competitions { competition-id: competition-id }) err-not-found))
    (flight-id (var-get next-flight-id))
    (current-stats (default-to { total-flights: u0, best-distance: u0, competitions-won: u0 }
                                (map-get? pilot-stats { pilot: tx-sender })))
  )
    (asserts! (get active competition) err-competition-ended)
    (asserts! (<= stacks-block-height (get end-height competition)) err-competition-ended)
    (asserts! (> distance u0) err-invalid-flight)

    (map-set flight-records
      { competition-id: competition-id, pilot: tx-sender, flight-id: flight-id }
      { design-id: design-id, distance: distance, recorded-at: stacks-block-height }
    )

    (map-set pilot-stats
      { pilot: tx-sender }
      {
        total-flights: (+ (get total-flights current-stats) u1),
        best-distance: (if (> distance (get best-distance current-stats)) distance (get best-distance current-stats)),
        competitions-won: (get competitions-won current-stats)
      }
    )

    (var-set next-flight-id (+ flight-id u1))
    (ok flight-id)
  )
)

(define-public (end-competition (competition-id uint))
  (let ((competition (unwrap! (map-get? competitions { competition-id: competition-id }) err-not-found)))
    (asserts! (is-eq tx-sender (get creator competition)) err-unauthorized)
    (map-set competitions
      { competition-id: competition-id }
      (merge competition { active: false })
    )
    (ok true)
  )
)

(define-read-only (get-competition (competition-id uint))
  (map-get? competitions { competition-id: competition-id })
)

(define-read-only (get-flight-record (competition-id uint) (pilot principal) (flight-id uint))
  (map-get? flight-records { competition-id: competition-id, pilot: pilot, flight-id: flight-id })
)

(define-read-only (get-pilot-stats (pilot principal))
  (map-get? pilot-stats { pilot: pilot })
)
