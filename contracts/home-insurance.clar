;; Home Insurance Risk Assessment
;; A property insurance platform with automated risk scoring using
;; property data, neighborhood statistics, and claim history analysis.

;; ----------------------
;; Constants & Types
;; ----------------------
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROPERTY-EXISTS (err u101))
(define-constant ERR-PROPERTY-NOT-FOUND (err u102))
(define-constant ERR-NEIGHBORHOOD-NOT-FOUND (err u103))
(define-constant ERR-NEIGHBORHOOD-EXISTS (err u104))
(define-constant ERR-ZERO-PARAM (err u105))

;; Risk score scale: 0 - 1000 (higher means riskier)
(define-constant SCORE-MAX u1000)

;; ----------------------
;; Data variables
;; ----------------------
(define-data-var contract-owner principal tx-sender)

;; Premium factor in microstx per risk unit (default 1000 = 0.001 STX per unit)
(define-data-var premium-per-unit uint u1000)

;; ----------------------
;; Data maps
;; ----------------------
;; Property basic data keyed by a property-id
(define-map properties
  { property-id: uint }
  {
    owner: principal,
    neighborhood-id: uint,
    year-built: uint,
    square-feet: uint,
    construction-score: uint
  }
)

;; Neighborhood risk stats keyed by a neighborhood-id
(define-map neighborhoods
  { neighborhood-id: uint }
  {
    crime-rate: uint,
    flood-zone: bool,
    fire-station-distance: uint,
    historical-loss-rate: uint
  }
)

;; Aggregated claim history per property
(define-map claim-history
  { property-id: uint }
  {
    total-claims: uint,
    total-paid: uint,
    last-claim-height: uint
  }
)

;; ----------------------
;; Admin helpers
;; ----------------------
(define-private (is-owner (who principal))
  (is-eq who (var-get contract-owner))
)

(define-public (set-premium-per-unit (value uint))
  (if (not (is-owner tx-sender))
      ERR-NOT-AUTHORIZED
      (if (is-eq value u0)
          ERR-ZERO-PARAM
          (begin
            (var-set premium-per-unit value)
            (ok value)
          )
      )
  )
)

;; ----------------------
;; Neighborhood management
;; ----------------------
(define-public (add-neighborhood
  (neighborhood-id uint)
  (crime-rate uint)
  (flood-zone bool)
  (fire-station-distance uint)
  (historical-loss-rate uint))
  (if (not (is-owner tx-sender))
      ERR-NOT-AUTHORIZED
      (match (map-get? neighborhoods { neighborhood-id: neighborhood-id })
        some-existing ERR-NEIGHBORHOOD-EXISTS
        (begin
          (map-set neighborhoods { neighborhood-id: neighborhood-id }
            {
              crime-rate: crime-rate,
              flood-zone: flood-zone,
              fire-station-distance: fire-station-distance,
              historical-loss-rate: historical-loss-rate
            }
          )
          (ok true)
        )
      )
  )
)

(define-public (update-neighborhood
  (neighborhood-id uint)
  (crime-rate uint)
  (flood-zone bool)
  (fire-station-distance uint)
  (historical-loss-rate uint))
  (if (not (is-owner tx-sender))
      ERR-NOT-AUTHORIZED
      (match (map-get? neighborhoods { neighborhood-id: neighborhood-id })
        some-existing
          (begin
            (map-set neighborhoods { neighborhood-id: neighborhood-id }
              {
                crime-rate: crime-rate,
                flood-zone: flood-zone,
                fire-station-distance: fire-station-distance,
                historical-loss-rate: historical-loss-rate
              }
            )
            (ok true)
          )
        ERR-NEIGHBORHOOD-NOT-FOUND
      )
  )
)

;; ----------------------
;; Property management
;; ----------------------
(define-public (register-property
  (property-id uint)
  (neighborhood-id uint)
  (year-built uint)
  (square-feet uint)
  (construction-score uint))
  (match (map-get? neighborhoods { neighborhood-id: neighborhood-id })
    some-nb
      (match (map-get? properties { property-id: property-id })
        some-existing ERR-PROPERTY-EXISTS
        (begin
          (map-set properties { property-id: property-id }
            {
              owner: tx-sender,
              neighborhood-id: neighborhood-id,
              year-built: year-built,
              square-feet: square-feet,
              construction-score: construction-score
            }
          )
          ;; initialize claim history
          (map-set claim-history { property-id: property-id }
            {
              total-claims: u0,
              total-paid: u0,
              last-claim-height: u0
            }
          )
          (ok true)
        )
      )
    ERR-NEIGHBORHOOD-NOT-FOUND
  )
)

(define-public (update-property
  (property-id uint)
  (neighborhood-id uint)
  (year-built uint)
  (square-feet uint)
  (construction-score uint))
  (match (map-get? properties { property-id: property-id })
    some-prop
      (if (is-eq tx-sender (get owner some-prop))
          (match (map-get? neighborhoods { neighborhood-id: neighborhood-id })
            some-nb
              (begin
                (map-set properties { property-id: property-id }
                  {
                    owner: (get owner some-prop),
                    neighborhood-id: neighborhood-id,
                    year-built: year-built,
                    square-feet: square-feet,
                    construction-score: construction-score
                  }
                )
                (ok true)
              )
            ERR-NEIGHBORHOOD-NOT-FOUND
          )
          ERR-NOT-AUTHORIZED
      )
    ERR-PROPERTY-NOT-FOUND
  )
)

;; ----------------------
;; Claims management
;; ----------------------
(define-public (record-claim (property-id uint) (paid uint))
  (match (map-get? properties { property-id: property-id })
    some-prop
      ;; allow property owner or contract owner to record a claim
      (if (or (is-eq tx-sender (get owner some-prop)) (is-owner tx-sender))
          (let
            (
              (hist (default-to { total-claims: u0, total-paid: u0, last-claim-height: u0 }
                     (map-get? claim-history { property-id: property-id })))
              (new-total-claims (+ u1 (get total-claims hist)))
              (new-total-paid (+ paid (get total-paid hist)))
            )
            (begin
              (map-set claim-history { property-id: property-id }
                {
                  total-claims: new-total-claims,
                  total-paid: new-total-paid,
                  last-claim-height: stacks-block-height
                }
              )
              (ok new-total-claims)
            )
          )
          ERR-NOT-AUTHORIZED
      )
    ERR-PROPERTY-NOT-FOUND
  )
)

;; ----------------------
;; Risk computation (read-only)
;; ----------------------
;; Risk model (heuristic):
;; - Age factor: newer is less risky. age = current-year - year-built (approx via block height).
;;   We'll approximate "age-score" as min(100, age / 3) where age is derived from block-height.
;; - Size factor: larger homes slightly higher risk: size-score = min(100, square-feet / 50).
;; - Construction factor: provided 0-100 (higher is worse).
;; - Neighborhood factors:
;;   crime-rate 0-100, flood-zone adds a fixed penalty, fire distance scaled, historical-loss-rate 0-100.
;; - Claims factor: each prior claim adds 30, capped, and total-paid contributes scaled.
;; We combine weighted sum, then scale to 0..1000.

(define-read-only (get-property (property-id uint))
  (match (map-get? properties { property-id: property-id })
    some-prop (ok some-prop)
    ERR-PROPERTY-NOT-FOUND
  )
)

(define-read-only (get-neighborhood (neighborhood-id uint))
  (match (map-get? neighborhoods { neighborhood-id: neighborhood-id })
    some-nb (ok some-nb)
    ERR-NEIGHBORHOOD-NOT-FOUND
  )
)

(define-read-only (get-claim-history (property-id uint))
  (ok (default-to { total-claims: u0, total-paid: u0, last-claim-height: u0 }
       (map-get? claim-history { property-id: property-id })))
)

(define-read-only (compute-risk (property-id uint))
  (match (map-get? properties { property-id: property-id })
    prop
      (let
        (
          (nb (unwrap-panic (map-get? neighborhoods { neighborhood-id: (get neighborhood-id prop) })))
          (hist (default-to { total-claims: u0, total-paid: u0, last-claim-height: u0 }
                 (map-get? claim-history { property-id: property-id })))

          ;; derive age-score using block-height as proxy for year progression
          (age (if (> stacks-block-height u210000) (- stacks-block-height u210000) u0))
          (age-score (if (> (/ age u3) u100) u100 (/ age u3)))
          (size-score (if (> (/ (get square-feet prop) u50) u100) u100 (/ (get square-feet prop) u50)))
          (construction-score (get construction-score prop))

          (crime-score (get crime-rate nb))
          (flood-score (if (get flood-zone nb) u25 u0))
          (fire-dist-score (if (> (/ (get fire-station-distance nb) u300) u100) u100 (/ (get fire-station-distance nb) u300)))
          (loss-rate-score (get historical-loss-rate nb))

          (claims-score (let (
                              (base (* u30 (get total-claims hist)))
                              (paid-part (if (> (/ (get total-paid hist) u1000000) u200) u200 (/ (get total-paid hist) u1000000)))
                             )
                           (if (> (+ base paid-part) u300) u300 (+ base paid-part))))

          ;; weights sum to 100
          (w-age u10)
          (w-size u5)
          (w-const u20)
          (w-crime u15)
          (w-flood u10)
          (w-fire u5)
          (w-loss u15)
          (w-claims u20)

          (weighted (+
                      (/ (* age-score w-age) u1)
                      (/ (* size-score w-size) u1)
                      (/ (* construction-score w-const) u1)
                      (/ (* crime-score w-crime) u1)
                      (/ (* flood-score w-flood) u1)
                      (/ (* fire-dist-score w-fire) u1)
                      (/ (* loss-rate-score w-loss) u1)
                      (/ (* claims-score w-claims) u1)))
          ;; weighted is 0..10000 (since each component 0..100 multiplied by weights summing to 100)
          (score (if (> (/ (* weighted u10) u100) SCORE-MAX) SCORE-MAX (/ (* weighted u10) u100)))
        )
        (ok score)
      )
    ERR-PROPERTY-NOT-FOUND
  )
)

(define-read-only (estimate-premium (property-id uint))
  (match (compute-risk property-id)
    ok-score (ok (* ok-score (var-get premium-per-unit)))
    err-e (err err-e)
  )
)
