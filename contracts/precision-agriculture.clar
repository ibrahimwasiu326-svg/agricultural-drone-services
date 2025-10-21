;; Agricultural Drone Services Contract

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_FLIGHT_NOT_FOUND (err u101))
(define-constant ERR_FIELD_NOT_FOUND (err u102))
(define-constant ERR_INVALID_COORDINATES (err u103))
(define-constant ERR_FLIGHT_ALREADY_COMPLETED (err u104))
(define-constant ERR_INSUFFICIENT_DATA (err u105))

(define-data-var next-flight-id uint u1)
(define-data-var next-field-id uint u1)
(define-data-var next-analysis-id uint u1)

(define-map registered-fields
  uint
  {
    owner: principal,
    field-name: (string-ascii 100),
    location: (string-ascii 200),
    acreage: uint,
    crop-type: (string-ascii 50),
    soil-type: (string-ascii 30),
    registered-at: uint
  }
)

(define-map flight-plans
  uint
  {
    field-id: uint,
    operator: principal,
    flight-date: uint,
    altitude: uint,
    coverage-area: uint,
    sensor-types: (list 5 (string-ascii 30)),
    weather-conditions: (string-ascii 100),
    status: (string-ascii 20)
  }
)

(define-map captured-data
  uint
  {
    flight-id: uint,
    data-type: (string-ascii 30),
    image-count: uint,
    coverage-percentage: uint,
    quality-score: uint,
    storage-location: (string-ascii 200),
    captured-at: uint
  }
)

(define-map analysis-results
  uint
  {
    flight-id: uint,
    field-id: uint,
    health-index: uint,
    pest-detection: bool,
    irrigation-needs: uint,
    yield-prediction: uint,
    recommendations: (string-ascii 500),
    analyzed-by: principal,
    analysis-date: uint
  }
)

(define-map authorized-operators principal bool)
(define-map field-access-permissions {field-id: uint, operator: principal} bool)

(define-public (add-operator (operator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-operators operator true))
  )
)

(define-public (register-field
  (field-name (string-ascii 100))
  (location (string-ascii 200))
  (acreage uint)
  (crop-type (string-ascii 50))
  (soil-type (string-ascii 30))
)
  (let ((field-id (var-get next-field-id)))
    (map-set registered-fields field-id {
      owner: tx-sender,
      field-name: field-name,
      location: location,
      acreage: acreage,
      crop-type: crop-type,
      soil-type: soil-type,
      registered-at: stacks-block-height
    })
    (var-set next-field-id (+ field-id u1))
    (ok field-id)
  )
)

(define-public (grant-field-access (field-id uint) (operator principal))
  (let ((field-data (unwrap! (map-get? registered-fields field-id) ERR_FIELD_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner field-data)) ERR_NOT_AUTHORIZED)
    (ok (map-set field-access-permissions {field-id: field-id, operator: operator} true))
  )
)

(define-public (create-flight-plan
  (field-id uint)
  (flight-date uint)
  (altitude uint)
  (coverage-area uint)
  (sensor-types (list 5 (string-ascii 30)))
  (weather-conditions (string-ascii 100))
)
  (begin
    (asserts! (is-some (map-get? registered-fields field-id)) ERR_FIELD_NOT_FOUND)
    (asserts! (default-to false (map-get? authorized-operators tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (default-to false (map-get? field-access-permissions {field-id: field-id, operator: tx-sender})) ERR_NOT_AUTHORIZED)
    (let ((flight-id (var-get next-flight-id)))
      (map-set flight-plans flight-id {
        field-id: field-id,
        operator: tx-sender,
        flight-date: flight-date,
        altitude: altitude,
        coverage-area: coverage-area,
        sensor-types: sensor-types,
        weather-conditions: weather-conditions,
        status: "PLANNED"
      })
      (var-set next-flight-id (+ flight-id u1))
      (ok flight-id)
    )
  )
)

(define-public (capture-flight-data
  (flight-id uint)
  (data-type (string-ascii 30))
  (image-count uint)
  (coverage-percentage uint)
  (quality-score uint)
  (storage-location (string-ascii 200))
)
  (let ((flight-data (unwrap! (map-get? flight-plans flight-id) ERR_FLIGHT_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get operator flight-data)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status flight-data) "PLANNED") ERR_FLIGHT_ALREADY_COMPLETED)
    (map-set captured-data flight-id {
      flight-id: flight-id,
      data-type: data-type,
      image-count: image-count,
      coverage-percentage: coverage-percentage,
      quality-score: quality-score,
      storage-location: storage-location,
      captured-at: stacks-block-height
    })
    (map-set flight-plans flight-id 
      (merge flight-data { status: "COMPLETED" })
    )
    (ok flight-id)
  )
)

(define-public (generate-analysis
  (flight-id uint)
  (health-index uint)
  (pest-detection bool)
  (irrigation-needs uint)
  (yield-prediction uint)
  (recommendations (string-ascii 500))
)
  (let ((flight-data (unwrap! (map-get? flight-plans flight-id) ERR_FLIGHT_NOT_FOUND)))
    (asserts! (default-to false (map-get? authorized-operators tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status flight-data) "COMPLETED") ERR_INSUFFICIENT_DATA)
    (let ((analysis-id (var-get next-analysis-id)))
      (map-set analysis-results analysis-id {
        flight-id: flight-id,
        field-id: (get field-id flight-data),
        health-index: health-index,
        pest-detection: pest-detection,
        irrigation-needs: irrigation-needs,
        yield-prediction: yield-prediction,
        recommendations: recommendations,
        analyzed-by: tx-sender,
        analysis-date: stacks-block-height
      })
      (var-set next-analysis-id (+ analysis-id u1))
      (ok analysis-id)
    )
  )
)

(define-public (update-flight-status (flight-id uint) (new-status (string-ascii 20)))
  (let ((flight-data (unwrap! (map-get? flight-plans flight-id) ERR_FLIGHT_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get operator flight-data)) ERR_NOT_AUTHORIZED)
    (ok (map-set flight-plans flight-id
      (merge flight-data { status: new-status })
    ))
  )
)

(define-read-only (get-field-info (field-id uint))
  (map-get? registered-fields field-id)
)

(define-read-only (get-flight-plan (flight-id uint))
  (map-get? flight-plans flight-id)
)

(define-read-only (get-flight-data (flight-id uint))
  (map-get? captured-data flight-id)
)

(define-read-only (get-analysis-results (analysis-id uint))
  (map-get? analysis-results analysis-id)
)

(define-read-only (check-field-access (field-id uint) (operator principal))
  (default-to false (map-get? field-access-permissions {field-id: field-id, operator: operator}))
)

(define-read-only (is-authorized-operator (operator principal))
  (default-to false (map-get? authorized-operators operator))
)

(define-read-only (calculate-field-health-score
  (health-index uint)
  (pest-factor uint)
  (irrigation-factor uint)
)
  (let (
    (base-score health-index)
    (pest-penalty (if (> pest-factor u0) u10 u0))
    (irrigation-bonus (if (> irrigation-factor u80) u5 u0))
  )
    (+ base-score irrigation-bonus (- pest-penalty))
  )
)
