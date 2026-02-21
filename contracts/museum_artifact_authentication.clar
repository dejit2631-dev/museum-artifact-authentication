;; title: museum_artifact_authentication
;; version: 1.0.0
;; summary: Smart contract for Museum Artifact Authentication

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-ARTIFACT-NOT-FOUND (err u404))
(define-constant ERR-ALREADY-AUTHENTICATED (err u409))
(define-constant ERR-INVALID-PROVENANCE (err u422))
(define-constant ERR-NOT-OWNER (err u403))
(define-constant ERR-AUTHENTICATION-PENDING (err u428))

;; Data structures
(define-data-var contract-owner principal tx-sender)
(define-data-var next-artifact-id uint u0)
(define-data-var authentication-fee uint u1000000)

;; Maps for artifact storage
(define-map artifacts
  { artifact-id: uint }
  {
    name: (string-ascii 256),
    description: (string-ascii 512),
    owner: principal,
    created-at: uint,
    authentication-status: (string-ascii 20),
    authentication-date: uint,
    authenticator: principal,
    provenance-chain: (list 5 principal)
  }
)

(define-map artifact-metadata
  { artifact-id: uint }
  {
    origin: (string-ascii 256),
    estimated-age: uint,
    material: (string-ascii 128),
    dimensions: (string-ascii 128),
    historical-significance: uint
  }
)

(define-map authentication-requests
  { artifact-id: uint }
  {
    requester: principal,
    status: (string-ascii 20),
    request-date: uint,
    assigned-to: (optional principal),
    notes: (string-ascii 256)
  }
)

(define-map expert-credentials
  { expert: principal }
  {
    is-active: bool,
    specialization: (string-ascii 128),
    authenticated-count: uint,
    reputation-score: uint
  }
)

;; Public function to register a new artifact
(define-public (register-artifact
  (name (string-ascii 256))
  (description (string-ascii 512))
  (origin (string-ascii 256))
  (estimated-age uint)
  (material (string-ascii 128))
  (dimensions (string-ascii 128)))
  (let
    ((artifact-id (var-get next-artifact-id)))
    (map-set artifacts
      { artifact-id: artifact-id }
      {
        name: name,
        description: description,
        owner: tx-sender,
        created-at: burn-block-height,
        authentication-status: "unverified",
        authentication-date: u0,
        authenticator: tx-sender,
        provenance-chain: (list tx-sender)
      }
    )
    (map-set artifact-metadata
      { artifact-id: artifact-id }
      {
        origin: origin,
        estimated-age: estimated-age,
        material: material,
        dimensions: dimensions,
        historical-significance: u0
      }
    )
    (var-set next-artifact-id (+ artifact-id u1))
    (ok artifact-id)
  )
)

;; Public function to request authentication
(define-public (request-authentication (artifact-id uint) (notes (string-ascii 256)))
  (let
    ((artifact (map-get? artifacts { artifact-id: artifact-id })))
    (if (is-none artifact)
      ERR-ARTIFACT-NOT-FOUND
      (if (not (is-eq (get owner (unwrap-panic artifact)) tx-sender))
        ERR-NOT-OWNER
        (begin
          (map-set authentication-requests
            { artifact-id: artifact-id }
            {
              requester: tx-sender,
              status: "pending",
              request-date: burn-block-height,
              assigned-to: none,
              notes: notes
            }
          )
          (ok true)
        )
      )
    )
  )
)

;; Public function for experts to authenticate artifacts
(define-public (authenticate-artifact
  (artifact-id uint)
  (historical-significance uint)
  (authenticity-confirmed bool))
  (let
    ((artifact (map-get? artifacts { artifact-id: artifact-id }))
     (expert-creds (map-get? expert-credentials { expert: tx-sender })))
    (if (is-none expert-creds)
      ERR-NOT-AUTHORIZED
      (if (is-none artifact)
        ERR-ARTIFACT-NOT-FOUND
        (if (is-eq (get authentication-status (unwrap-panic artifact)) "authenticated")
          ERR-ALREADY-AUTHENTICATED
          (begin
            (map-set artifacts
              { artifact-id: artifact-id }
              (merge
                (unwrap-panic artifact)
                {
                  authentication-status: (if authenticity-confirmed "authenticated" "rejected"),
                  authentication-date: burn-block-height,
                  authenticator: tx-sender
                }
              )
            )
            (map-set artifact-metadata
              { artifact-id: artifact-id }
              (merge
                (unwrap-panic (map-get? artifact-metadata { artifact-id: artifact-id }))
                { historical-significance: historical-significance }
              )
            )
            (map-set expert-credentials
              { expert: tx-sender }
              (merge
                (unwrap-panic expert-creds)
                { authenticated-count: (+ (get authenticated-count (unwrap-panic expert-creds)) u1) }
              )
            )
            (ok true)
          )
        )
      )
    )
  )
)

;; Public function to register experts
(define-public (register-expert
  (expert principal)
  (specialization (string-ascii 128)))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    ERR-NOT-AUTHORIZED
    (begin
      (map-set expert-credentials
        { expert: expert }
        {
          is-active: true,
          specialization: specialization,
          authenticated-count: u0,
          reputation-score: u100
        }
      )
      (ok true)
    )
  )
)

;; Public function to transfer artifact ownership
(define-public (transfer-artifact (artifact-id uint) (new-owner principal))
  (let
    ((artifact (map-get? artifacts { artifact-id: artifact-id })))
    (if (is-none artifact)
      ERR-ARTIFACT-NOT-FOUND
      (if (not (is-eq (get owner (unwrap-panic artifact)) tx-sender))
        ERR-NOT-OWNER
        (begin
          (map-set artifacts
            { artifact-id: artifact-id }
            (merge
              (unwrap-panic artifact)
              { owner: new-owner }
            )
          )
          (ok true)
        )
      )
    )
  )
)

;; Read-only function to get artifact details
(define-read-only (get-artifact (artifact-id uint))
  (map-get? artifacts { artifact-id: artifact-id })
)

;; Read-only function to get artifact metadata
(define-read-only (get-artifact-metadata (artifact-id uint))
  (map-get? artifact-metadata { artifact-id: artifact-id })
)

;; Read-only function to get authentication request status
(define-read-only (get-authentication-status (artifact-id uint))
  (map-get? authentication-requests { artifact-id: artifact-id })
)

;; Read-only function to get expert credentials
(define-read-only (get-expert-info (expert principal))
  (map-get? expert-credentials { expert: expert })
)

;; Read-only function to check if artifact is authenticated
(define-read-only (is-authenticated (artifact-id uint))
  (let
    ((artifact (map-get? artifacts { artifact-id: artifact-id })))
    (if (is-none artifact)
      false
      (is-eq (get authentication-status (unwrap-panic artifact)) "authenticated")
    )
  )
)
