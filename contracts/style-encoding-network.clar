
;; title: style-encoding-network
;; version: 1.0.0
;; summary: A neural network system for encoding musical style characteristics
;; description: Analyzes musical pieces to extract style-defining features, builds style profiles, and separates content from style using neural representations

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u1000))
(define-constant ERR_STYLE_NOT_FOUND (err u1001))
(define-constant ERR_STYLE_EXISTS (err u1002))
(define-constant ERR_INVALID_PARAMETERS (err u1003))
(define-constant ERR_INSUFFICIENT_BALANCE (err u1004))

;; Style encoding constants
(define-constant HARMONIC_FEATURES_WEIGHT u10)
(define-constant RHYTHMIC_FEATURES_WEIGHT u8)
(define-constant INSTRUMENTATION_FEATURES_WEIGHT u7)
(define-constant PRODUCTION_FEATURES_WEIGHT u6)
(define-constant MIN_FEATURE_DIMENSION u3)
(define-constant MAX_FEATURE_DIMENSION u32)
(define-constant MAX_STYLES_PER_USER u50)
(define-constant REGISTRATION_FEE u100000000) ;; 1 STX
(define-constant STYLE_ENCODING_FEE u10000000) ;; 0.1 STX

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Style feature types for organizing style characteristics
(define-constant FEATURE_TYPE_HARMONIC u1)
(define-constant FEATURE_TYPE_RHYTHMIC u2)
(define-constant FEATURE_TYPE_INSTRUMENTATION u3)
(define-constant FEATURE_TYPE_PRODUCTION u4)

;; Data structures

;; Style profiles - stores encoded representations of musical styles
(define-map style-profiles
  { style-id: (string-ascii 64) }
  {
    owner: principal,
    name: (string-ascii 64),
    description: (string-ascii 256),
    harmonic-features: (list 5 int),  ;; Reduced size for simplicity
    rhythmic-features: (list 5 int),  ;; Reduced size for simplicity
    instrumentation-features: (list 5 int),  ;; Reduced size for simplicity
    production-features: (list 5 int),  ;; Reduced size for simplicity
    creation-height: uint,
    total-uses: uint
  }
)

;; User profiles - tracks styles created by users
(define-map user-profiles
  { user: principal }
  {
    styles: (list 5 (string-ascii 64)),  ;; Reduced size for simplicity
    reputation: uint,
    registered: bool
  }
)

;; Style statistics - tracks usage and popularity of style profiles
(define-map style-statistics
  { style-id: (string-ascii 64) }
  {
    popularity-score: uint,
    genre-category: (string-ascii 32),
    era-category: (string-ascii 32),
    compatibility-index: uint
  }
)

;; Total styles counter
(define-data-var total-styles-count uint u0)

;; Public functions

;; Register a user to start creating and using style profiles
(define-public (register-user)
  (let
    (
      (user-exists (default-to false (get registered (map-get? user-profiles { user: tx-sender }))))
    )
    (asserts! (not user-exists) ERR_UNAUTHORIZED)
    (asserts! (>= (stx-get-balance tx-sender) REGISTRATION_FEE) ERR_INSUFFICIENT_BALANCE)

    ;; Set up new user profile
    (map-set user-profiles
      { user: tx-sender }
      {
        styles: (list),
        reputation: u0,
        registered: true
      }
    )
    (ok true)
  )
)

;; Create a new style profile from encoded neural features
(define-public (create-style-profile
    (style-id (string-ascii 64))
    (name (string-ascii 64))
    (description (string-ascii 256))
    (harmonic-features (list 5 int))
    (rhythmic-features (list 5 int))
    (instrumentation-features (list 5 int))
    (production-features (list 5 int))
    (genre-category (string-ascii 32))
    (era-category (string-ascii 32)))
  (let
    (
      (user-data (default-to { styles: (list), reputation: u0, registered: false } 
                           (map-get? user-profiles { user: tx-sender })))
      (style-exists (is-some (map-get? style-profiles { style-id: style-id })))
      (current-styles (get styles user-data))
    )
    ;; Validate inputs
    (asserts! (get registered user-data) ERR_UNAUTHORIZED)
    (asserts! (not style-exists) ERR_STYLE_EXISTS)
    (asserts! (>= (stx-get-balance tx-sender) STYLE_ENCODING_FEE) ERR_INSUFFICIENT_BALANCE)
    (asserts! (< (len current-styles) MAX_STYLES_PER_USER) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= (len harmonic-features) MIN_FEATURE_DIMENSION) 
                   (<= (len harmonic-features) MAX_FEATURE_DIMENSION)) 
             ERR_INVALID_PARAMETERS)
    (asserts! (and (>= (len rhythmic-features) MIN_FEATURE_DIMENSION) 
                   (<= (len rhythmic-features) MAX_FEATURE_DIMENSION)) 
             ERR_INVALID_PARAMETERS)
    (asserts! (and (>= (len instrumentation-features) MIN_FEATURE_DIMENSION) 
                   (<= (len instrumentation-features) MAX_FEATURE_DIMENSION)) 
             ERR_INVALID_PARAMETERS)
    (asserts! (and (>= (len production-features) MIN_FEATURE_DIMENSION) 
                   (<= (len production-features) MAX_FEATURE_DIMENSION)) 
             ERR_INVALID_PARAMETERS)

    ;; Create style profile
    (map-set style-profiles
      { style-id: style-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        harmonic-features: harmonic-features,
        rhythmic-features: rhythmic-features,
        instrumentation-features: instrumentation-features,
        production-features: production-features,
        creation-height: u0,
        total-uses: u0
      }
    )

    ;; Update style statistics
    (map-set style-statistics
      { style-id: style-id }
      {
        popularity-score: u0,
        genre-category: genre-category,
        era-category: era-category,
        compatibility-index: u50  ;; Default midrange compatibility
      }
    )

;; Add style to user's profile
    ;; Use a limited number of styles (max 5) for simplicity
    (let
      (
        (new-styles (unwrap-panic
                     (as-max-len? (append current-styles style-id) u5)))
      )
      (map-set user-profiles
        { user: tx-sender }
        (merge user-data { styles: new-styles })
      )
    )

    ;; Increment total styles counter
    (var-set total-styles-count (+ (var-get total-styles-count) u1))

    (ok true)
  )
)

;; Update an existing style profile
(define-public (update-style-profile
    (style-id (string-ascii 64))
    (name (string-ascii 64))
    (description (string-ascii 256))
    (harmonic-features (list 5 int))
    (rhythmic-features (list 5 int))
    (instrumentation-features (list 5 int))
    (production-features (list 5 int)))
  (let
    (
      (style-data (unwrap! (map-get? style-profiles { style-id: style-id }) ERR_STYLE_NOT_FOUND))
    )
    ;; Verify ownership
    (asserts! (is-eq (get owner style-data) tx-sender) ERR_UNAUTHORIZED)
    
    ;; Update the style profile
    (map-set style-profiles
      { style-id: style-id }
      (merge style-data {
        name: name,
        description: description,
        harmonic-features: harmonic-features,
        rhythmic-features: rhythmic-features,
        instrumentation-features: instrumentation-features,
        production-features: production-features
      })
    )

    (ok true)
  )
)

;; Use a style profile and increment its usage counter
(define-public (use-style-profile (style-id (string-ascii 64)))
  (let
    (
      (style-data (unwrap! (map-get? style-profiles { style-id: style-id }) ERR_STYLE_NOT_FOUND))
      (user-data (default-to { styles: (list), reputation: u0, registered: false } 
                           (map-get? user-profiles { user: tx-sender })))
      (style-stats (default-to { 
                      popularity-score: u0, 
                      genre-category: "", 
                      era-category: "", 
                      compatibility-index: u0 
                    } 
                    (map-get? style-statistics { style-id: style-id })))
    )
    ;; Verify user is registered
    (asserts! (get registered user-data) ERR_UNAUTHORIZED)

    ;; Update usage statistics
    (map-set style-profiles
      { style-id: style-id }
      (merge style-data { total-uses: (+ (get total-uses style-data) u1) })
    )

    ;; Update popularity score
    (map-set style-statistics
      { style-id: style-id }
      (merge style-stats { popularity-score: (+ (get popularity-score style-stats) u1) })
    )

    (ok true)
  )
)

;; Read-only functions

;; Get style profile details
(define-read-only (get-style-profile (style-id (string-ascii 64)))
  (map-get? style-profiles { style-id: style-id })
)

;; Get style statistics
(define-read-only (get-style-statistics (style-id (string-ascii 64)))
  (map-get? style-statistics { style-id: style-id })
)

;; Get user profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

;; Get total styles count
(define-read-only (get-total-styles-count)
  (var-get total-styles-count)
)

;; Calculate style compatibility between two styles
(define-read-only (calculate-style-compatibility 
    (style-id-1 (string-ascii 64)) 
    (style-id-2 (string-ascii 64)))
  (let
    (
      (style-1 (unwrap! (map-get? style-profiles { style-id: style-id-1 }) ERR_STYLE_NOT_FOUND))
      (style-2 (unwrap! (map-get? style-profiles { style-id: style-id-2 }) ERR_STYLE_NOT_FOUND))
    )
    ;; Calculate a simple compatibility score based on feature similarity
    (ok (+ 
         (* HARMONIC_FEATURES_WEIGHT (calculate-feature-similarity 
                                      (get harmonic-features style-1) 
                                      (get harmonic-features style-2)))
         (* RHYTHMIC_FEATURES_WEIGHT (calculate-feature-similarity 
                                      (get rhythmic-features style-1) 
                                      (get rhythmic-features style-2)))
         (* INSTRUMENTATION_FEATURES_WEIGHT (calculate-feature-similarity 
                                      (get instrumentation-features style-1) 
                                      (get instrumentation-features style-2)))
         (* PRODUCTION_FEATURES_WEIGHT (calculate-feature-similarity 
                                      (get production-features style-1) 
                                      (get production-features style-2)))
        ))
  )
)

;; Private functions

;; Helper function to calculate absolute value since Clarity doesn't have built-in abs
(define-private (abs-diff (a int) (b int))
  (if (< (- a b) 0)
      (* (- a b) (- 0 1))
      (- a b)
  )
)

;; Calculate similarity between two feature vectors
;; This is a simplified version that just checks the first few elements
(define-private (calculate-feature-similarity (features-1 (list 5 int)) (features-2 (list 5 int)))
  (let
    (
      ;; Use only the first 3 elements for simplicity
      (diff-0 (abs-diff (unwrap-panic (element-at features-1 u0)) (unwrap-panic (element-at features-2 u0))))
      (diff-1 (abs-diff (unwrap-panic (element-at features-1 u1)) (unwrap-panic (element-at features-2 u1))))
      (diff-2 (abs-diff (unwrap-panic (element-at features-1 u2)) (unwrap-panic (element-at features-2 u2))))
      (total-diff (+ diff-0 diff-1 diff-2))
    )
    ;; Normalize difference to a 0-100 scale where 100 means maximum similarity
    ;; This assumes max difference of 1000 per feature element
    ;; Convert to proper types
    (if (> total-diff 3000)
      u0  ;; If difference is too large, return 0 similarity
      (- u100 (/ (* (to-uint total-diff) u100) u3000))
    )
  )
)
