;; Book Club Service Contract
;; Handles book recommendations and rating system

(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-BOOK-NOT-FOUND (err u201))
(define-constant ERR-INVALID-RATING (err u202))
(define-constant ERR-ALREADY-RATED (err u203))
(define-constant ERR-INVALID-INPUT (err u204))

;; Data Variables
(define-data-var next-recommendation-id uint u1)

;; Book Ratings (1-5 stars)
(define-map book-ratings
  { book-id: uint, rater: principal }
  {
    rating: uint,
    review: (string-ascii 300),
    rated-at: uint
  }
)

;; Book Rating Summaries
(define-map book-rating-summary
  { book-id: uint }
  {
    total-ratings: uint,
    sum-ratings: uint,
    average-rating: uint
  }
)

;; Book Recommendations
(define-map recommendations
  { recommendation-id: uint }
  {
    book-id: uint,
    recommender: principal,
    reason: (string-ascii 200),
    target-audience: (string-ascii 100),
    created-at: uint,
    upvotes: uint,
    downvotes: uint
  }
)

;; Recommendation Votes
(define-map recommendation-votes
  { recommendation-id: uint, voter: principal }
  { vote: bool, voted-at: uint } ;; true = upvote, false = downvote
)

;; Reading Lists
(define-map reading-lists
  { owner: principal, list-name: (string-ascii 50) }
  {
    created-at: uint,
    is-public: bool,
    book-count: uint,
    description: (string-ascii 200)
  }
)

;; Books in Reading Lists
(define-map reading-list-books
  { owner: principal, list-name: (string-ascii 50), book-id: uint }
  { added-at: uint, priority: uint }
)

;; === RATING FUNCTIONS ===

;; Rate a book
(define-public (rate-book (book-id uint) (rating uint) (review (string-ascii 300)))
  (begin
    ;; Validate rating range
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-RATING)
    (asserts! (is-none (map-get? book-ratings { book-id: book-id, rater: tx-sender })) ERR-ALREADY-RATED)

    ;; Add the rating
    (map-set book-ratings
      { book-id: book-id, rater: tx-sender }
      {
        rating: rating,
        review: review,
        rated-at: stacks-block-height
      }
    )

    ;; Update rating summary
    (update-rating-summary book-id rating)
    (ok true)
  )
)

;; Update rating summary (private function)
(define-private (update-rating-summary (book-id uint) (new-rating uint))
  (let ((current-summary (default-to
                           { total-ratings: u0, sum-ratings: u0, average-rating: u0 }
                           (map-get? book-rating-summary { book-id: book-id })))
        (new-total (+ (get total-ratings current-summary) u1))
        (new-sum (+ (get sum-ratings current-summary) new-rating)))
    (map-set book-rating-summary
      { book-id: book-id }
      {
        total-ratings: new-total,
        sum-ratings: new-sum,
        average-rating: (/ new-sum new-total)
      }
    )
  )
)

;; === RECOMMENDATION FUNCTIONS ===

;; Create a book recommendation
(define-public (create-recommendation (book-id uint)
                                    (reason (string-ascii 200))
                                    (target-audience (string-ascii 100)))
  (let ((recommendation-id (var-get next-recommendation-id)))
    ;; Validate input
    (asserts! (> (len reason) u0) ERR-INVALID-INPUT)
    (asserts! (> book-id u0) ERR-INVALID-INPUT)

    (map-set recommendations
      { recommendation-id: recommendation-id }
      {
        book-id: book-id,
        recommender: tx-sender,
        reason: reason,
        target-audience: target-audience,
        created-at: stacks-block-height,
        upvotes: u0,
        downvotes: u0
      }
    )

    (var-set next-recommendation-id (+ recommendation-id u1))
    (ok recommendation-id)
  )
)

;; Vote on a recommendation
(define-public (vote-recommendation (recommendation-id uint) (upvote bool))
  (let ((recommendation-data (unwrap! (map-get? recommendations { recommendation-id: recommendation-id }) (err u205)))
        (existing-vote (map-get? recommendation-votes { recommendation-id: recommendation-id, voter: tx-sender })))

    ;; If user already voted, remove the old vote from counts
    (let ((updated-recommendation (match existing-vote
                                    prev-vote (if (get vote prev-vote)
                                                (merge recommendation-data { upvotes: (- (get upvotes recommendation-data) u1) })
                                                (merge recommendation-data { downvotes: (- (get downvotes recommendation-data) u1) }))
                                    recommendation-data)))

      ;; Add new vote
      (map-set recommendation-votes
        { recommendation-id: recommendation-id, voter: tx-sender }
        { vote: upvote, voted-at: stacks-block-height }
      )

      ;; Update recommendation counts
      (map-set recommendations
        { recommendation-id: recommendation-id }
        (if upvote
          (merge updated-recommendation { upvotes: (+ (get upvotes updated-recommendation) u1) })
          (merge updated-recommendation { downvotes: (+ (get downvotes updated-recommendation) u1) })
        )
      )
    )

    (ok true)
  )
)

;; === READING LIST FUNCTIONS ===

;; Create a reading list
(define-public (create-reading-list (list-name (string-ascii 50))
                                  (description (string-ascii 200))
                                  (is-public bool))
  (begin
    (asserts! (> (len list-name) u0) ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? reading-lists { owner: tx-sender, list-name: list-name })) (err u206)) ;; List already exists

    (map-set reading-lists
      { owner: tx-sender, list-name: list-name }
      {
        created-at: stacks-block-height,
        is-public: is-public,
        book-count: u0,
        description: description
      }
    )

    (ok true)
  )
)

;; Add book to reading list
(define-public (add-to-reading-list (list-name (string-ascii 50)) (book-id uint) (priority uint))
  (let ((list-data (unwrap! (map-get? reading-lists { owner: tx-sender, list-name: list-name }) (err u207))))
    ;; Validate input
    (asserts! (> book-id u0) ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? reading-list-books { owner: tx-sender, list-name: list-name, book-id: book-id })) (err u208)) ;; Already in list

    (map-set reading-list-books
      { owner: tx-sender, list-name: list-name, book-id: book-id }
      { added-at: stacks-block-height, priority: priority }
    )

    (map-set reading-lists
      { owner: tx-sender, list-name: list-name }
      (merge list-data { book-count: (+ (get book-count list-data) u1) })
    )

    (ok true)
  )
)

;; === READ-ONLY FUNCTIONS ===

;; Get book rating
(define-read-only (get-book-rating (book-id uint) (rater principal))
  (map-get? book-ratings { book-id: book-id, rater: rater })
)

;; Get book rating summary
(define-read-only (get-book-rating-summary (book-id uint))
  (map-get? book-rating-summary { book-id: book-id })
)

;; Get recommendation
(define-read-only (get-recommendation (recommendation-id uint))
  (map-get? recommendations { recommendation-id: recommendation-id })
)

;; Get user's vote on recommendation
(define-read-only (get-recommendation-vote (recommendation-id uint) (voter principal))
  (map-get? recommendation-votes { recommendation-id: recommendation-id, voter: voter })
)

;; Get reading list
(define-read-only (get-reading-list (owner principal) (list-name (string-ascii 50)))
  (map-get? reading-lists { owner: owner, list-name: list-name })
)

;; Check if book is in reading list
(define-read-only (is-in-reading-list (owner principal) (list-name (string-ascii 50)) (book-id uint))
  (is-some (map-get? reading-list-books { owner: owner, list-name: list-name, book-id: book-id }))
)

;; Get next recommendation ID
(define-read-only (get-next-recommendation-id)
  (var-get next-recommendation-id)
)
