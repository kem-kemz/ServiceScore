;; title: ServiceScore
;; version: 1.0.0
;; summary: Service provider reputation oracle with category-specific scoring
;; description: Tracks reliability, quality consistency, and customer feedback with weighted scoring per service category

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-score (err u103))
(define-constant err-invalid-weight (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-category (err u106))

;; Scoring constants
(define-constant max-score u100)
(define-constant min-score u0)
(define-constant total-weight u100)

;; Data Variables
(define-data-var next-provider-id uint u1)
(define-data-var next-category-id uint u1)
(define-data-var next-review-id uint u1)

;; Data Maps

;; Service Categories with scoring weights
(define-map service-categories
    uint
    {
        name: (string-ascii 50),
        reliability-weight: uint,
        quality-weight: uint,
        feedback-weight: uint,
        active: bool
    }
)

;; Category name to ID mapping
(define-map category-name-to-id (string-ascii 50) uint)

;; Service Providers
(define-map service-providers
    uint
    {
        address: principal,
        name: (string-ascii 100),
        category-id: uint,
        total-reviews: uint,
        active: bool,
        registered-at: uint
    }
)

;; Provider address to ID mapping
(define-map provider-address-to-id principal uint)

;; Provider Scores (aggregated metrics)
(define-map provider-scores
    uint
    {
        reliability-score: uint,
        quality-score: uint,
        feedback-score: uint,
        overall-score: uint,
        last-updated: uint
    }
)

;; Individual Reviews/Feedback
(define-map reviews
    uint
    {
        provider-id: uint,
        reviewer: principal,
        reliability-rating: uint,
        quality-rating: uint,
        feedback-rating: uint,
        comment: (string-utf8 500),
        timestamp: uint
    }
)

;; Track reviews by provider
(define-map provider-review-ids
    { provider-id: uint, review-index: uint }
    uint
)

;; Private Functions

;; Calculate weighted overall score
(define-private (calculate-overall-score (reliability uint) (quality uint) (feedback uint) (category-id uint))
    (let
        (
            (category (unwrap! (map-get? service-categories category-id) u0))
            (rel-weight (get reliability-weight category))
            (qual-weight (get quality-weight category))
            (feed-weight (get feedback-weight category))
        )
        (/
            (+
                (* reliability rel-weight)
                (* quality qual-weight)
                (* feedback feed-weight)
            )
            total-weight
        )
    )
)

;; Update provider scores based on new review
(define-private (update-provider-scores (provider-id uint) (reliability uint) (quality uint) (feedback uint) (current-height uint))
    (let
        (
            (provider (unwrap! (map-get? service-providers provider-id) false))
            (current-scores (default-to
                {
                    reliability-score: u0,
                    quality-score: u0,
                    feedback-score: u0,
                    overall-score: u0,
                    last-updated: u0
                }
                (map-get? provider-scores provider-id)
            ))
            (total-reviews (get total-reviews provider))
            (category-id (get category-id provider))
            ;; Calculate new average scores
            (new-reliability (/ (+ (* (get reliability-score current-scores) total-reviews) reliability) (+ total-reviews u1)))
            (new-quality (/ (+ (* (get quality-score current-scores) total-reviews) quality) (+ total-reviews u1)))
            (new-feedback (/ (+ (* (get feedback-score current-scores) total-reviews) feedback) (+ total-reviews u1)))
            (new-overall (calculate-overall-score new-reliability new-quality new-feedback category-id))
        )
        (map-set provider-scores provider-id
            {
                reliability-score: new-reliability,
                quality-score: new-quality,
                feedback-score: new-feedback,
                overall-score: new-overall,
                last-updated: current-height
            }
        )
        true
    )
)

;; Public Functions

;; Create a new service category
(define-public (create-category (name (string-ascii 50)) (reliability-weight uint) (quality-weight uint) (feedback-weight uint))
    (let
        (
            (category-id (var-get next-category-id))
        )
        ;; Only owner can create categories
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        ;; Ensure category doesn't already exist
        (asserts! (is-none (map-get? category-name-to-id name)) err-already-exists)
        ;; Validate weights sum to 100
        (asserts! (is-eq (+ (+ reliability-weight quality-weight) feedback-weight) total-weight) err-invalid-weight)

        ;; Create category
        (map-set service-categories category-id
            {
                name: name,
                reliability-weight: reliability-weight,
                quality-weight: quality-weight,
                feedback-weight: feedback-weight,
                active: true
            }
        )
        (map-set category-name-to-id name category-id)
        (var-set next-category-id (+ category-id u1))
        (ok category-id)
    )
)

;; Update category weights
(define-public (update-category-weights (category-id uint) (reliability-weight uint) (quality-weight uint) (feedback-weight uint))
    (let
        (
            (category (unwrap! (map-get? service-categories category-id) err-not-found))
        )
        ;; Only owner can update categories
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        ;; Validate weights sum to 100
        (asserts! (is-eq (+ (+ reliability-weight quality-weight) feedback-weight) total-weight) err-invalid-weight)

        ;; Update weights
        (map-set service-categories category-id
            (merge category {
                reliability-weight: reliability-weight,
                quality-weight: quality-weight,
                feedback-weight: feedback-weight
            })
        )
        (ok true)
    )
)

;; Register a new service provider
(define-public (register-provider (name (string-ascii 100)) (category-id uint))
    (let
        (
            (provider-id (var-get next-provider-id))
        )
        ;; Ensure provider doesn't already exist
        (asserts! (is-none (map-get? provider-address-to-id tx-sender)) err-already-exists)
        ;; Ensure category exists and is active
        (asserts! (get active (unwrap! (map-get? service-categories category-id) err-invalid-category)) err-invalid-category)

        ;; Register provider
        (map-set service-providers provider-id
            {
                address: tx-sender,
                name: name,
                category-id: category-id,
                total-reviews: u0,
                active: true,
                registered-at: stacks-block-height
            }
        )
        (map-set provider-address-to-id tx-sender provider-id)
        (var-set next-provider-id (+ provider-id u1))
        (ok provider-id)
    )
)

;; Submit a review for a service provider
(define-public (submit-review
    (provider-id uint)
    (reliability-rating uint)
    (quality-rating uint)
    (feedback-rating uint)
    (comment (string-utf8 500)))
    (let
        (
            (review-id (var-get next-review-id))
            (provider (unwrap! (map-get? service-providers provider-id) err-not-found))
            (total-reviews (get total-reviews provider))
        )
        ;; Validate provider is active
        (asserts! (get active provider) err-not-found)
        ;; Validate ratings are within range
        (asserts! (and (<= reliability-rating max-score) (>= reliability-rating min-score)) err-invalid-score)
        (asserts! (and (<= quality-rating max-score) (>= quality-rating min-score)) err-invalid-score)
        (asserts! (and (<= feedback-rating max-score) (>= feedback-rating min-score)) err-invalid-score)
        ;; Ensure reviewer is not the provider
        (asserts! (not (is-eq tx-sender (get address provider))) err-unauthorized)

        ;; Create review
        (map-set reviews review-id
            {
                provider-id: provider-id,
                reviewer: tx-sender,
                reliability-rating: reliability-rating,
                quality-rating: quality-rating,
                feedback-rating: feedback-rating,
                comment: comment,
                timestamp: stacks-block-height
            }
        )

        ;; Link review to provider
        (map-set provider-review-ids { provider-id: provider-id, review-index: total-reviews } review-id)

        ;; Update provider review count
        (map-set service-providers provider-id
            (merge provider { total-reviews: (+ total-reviews u1) })
        )

        ;; Update provider scores
        (update-provider-scores provider-id reliability-rating quality-rating feedback-rating stacks-block-height)
        (var-set next-review-id (+ review-id u1))
        (ok review-id)
    )
)

;; Deactivate a provider (only owner or provider themselves)
(define-public (deactivate-provider (provider-id uint))
    (let
        (
            (provider (unwrap! (map-get? service-providers provider-id) err-not-found))
        )
        ;; Only owner or provider can deactivate
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get address provider))) err-unauthorized)

        (map-set service-providers provider-id
            (merge provider { active: false })
        )
        (ok true)
    )
)

;; Reactivate a provider (only owner)
(define-public (reactivate-provider (provider-id uint))
    (let
        (
            (provider (unwrap! (map-get? service-providers provider-id) err-not-found))
        )
        ;; Only owner can reactivate
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)

        (map-set service-providers provider-id
            (merge provider { active: true })
        )
        (ok true)
    )
)

;; Read-only Functions

;; Get category details
(define-read-only (get-category (category-id uint))
    (ok (map-get? service-categories category-id))
)

;; Get category by name
(define-read-only (get-category-by-name (name (string-ascii 50)))
    (match (map-get? category-name-to-id name)
        category-id (ok (map-get? service-categories category-id))
        (ok none)
    )
)

;; Get provider details
(define-read-only (get-provider (provider-id uint))
    (ok (map-get? service-providers provider-id))
)

;; Get provider by address
(define-read-only (get-provider-by-address (address principal))
    (match (map-get? provider-address-to-id address)
        provider-id (ok (map-get? service-providers provider-id))
        (ok none)
    )
)

;; Get provider scores
(define-read-only (get-provider-scores (provider-id uint))
    (ok (map-get? provider-scores provider-id))
)

;; Get provider overall score
(define-read-only (get-provider-overall-score (provider-id uint))
    (match (map-get? provider-scores provider-id)
        scores (ok (some (get overall-score scores)))
        (ok none)
    )
)

;; Get review details
(define-read-only (get-review (review-id uint))
    (ok (map-get? reviews review-id))
)

;; Get review ID for a provider at specific index
(define-read-only (get-provider-review-id (provider-id uint) (review-index uint))
    (ok (map-get? provider-review-ids { provider-id: provider-id, review-index: review-index }))
)

;; Get contract statistics
(define-read-only (get-contract-stats)
    (ok {
        total-providers: (- (var-get next-provider-id) u1),
        total-categories: (- (var-get next-category-id) u1),
        total-reviews: (- (var-get next-review-id) u1)
    })
)
