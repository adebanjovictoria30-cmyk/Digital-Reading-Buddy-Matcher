;; reading-buddy-matcher.clar
;; Core contract for pairing readers and tracking progress

(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-reader-not-found (err u101))
(define-constant err-already-paired (err u102))
(define-constant err-invalid-level (err u103))
(define-constant err-pair-not-found (err u104))

(define-map readers
  { reader: principal }
  {
    reading-level: uint,
    is-mentor: bool,
    paired-with: (optional principal),
    books-completed: uint,
    joined-at: uint
  })

(define-map reading-pairs
  { pair-id: uint }
  {
    mentor: principal,
    mentee: principal,
    created-at: uint,
    books-read-together: uint,
    active: bool
  })

(define-data-var next-pair-id uint u1)

(define-public (register-reader (reading-level uint) (is-mentor bool))
  (let ((reader-data {
    reading-level: reading-level,
    is-mentor: is-mentor,
    paired-with: none,
    books-completed: u0,
    joined-at: stacks-block-height
  }))
    (asserts! (and (>= reading-level u1) (<= reading-level u10)) err-invalid-level)
    (map-set readers { reader: tx-sender } reader-data)
    (ok true)))

(define-public (create-pair (mentor principal) (mentee principal))
  (let (
    (mentor-data (unwrap! (map-get? readers { reader: mentor }) err-reader-not-found))
    (mentee-data (unwrap! (map-get? readers { reader: mentee }) err-reader-not-found))
    (pair-id (var-get next-pair-id))
  )
    (asserts! (get is-mentor mentor-data) err-not-authorized)
    (asserts! (not (get is-mentor mentee-data)) err-not-authorized)
    (asserts! (is-none (get paired-with mentor-data)) err-already-paired)
    (asserts! (is-none (get paired-with mentee-data)) err-already-paired)

    (map-set readers { reader: mentor }
      (merge mentor-data { paired-with: (some mentee) }))
    (map-set readers { reader: mentee }
      (merge mentee-data { paired-with: (some mentor) }))

    (map-set reading-pairs { pair-id: pair-id } {
      mentor: mentor,
      mentee: mentee,
      created-at: stacks-block-height,
      books-read-together: u0,
      active: true
    })

    (var-set next-pair-id (+ pair-id u1))
    (ok pair-id)))

(define-public (log-book-completion (reader principal))
  (let (
    (reader-data (unwrap! (map-get? readers { reader: reader }) err-reader-not-found))
  )
    (asserts! (or (is-eq tx-sender reader) (is-eq tx-sender contract-owner)) err-not-authorized)

    (map-set readers { reader: reader }
      (merge reader-data { books-completed: (+ (get books-completed reader-data) u1) }))
    (ok true)))



(define-public (update-pair-progress (pair-id uint))
  (let ((pair-data (unwrap! (map-get? reading-pairs { pair-id: pair-id }) err-pair-not-found)))
    (asserts! (or
      (is-eq tx-sender (get mentor pair-data))
      (is-eq tx-sender (get mentee pair-data))
      (is-eq tx-sender contract-owner)) err-not-authorized)

    (map-set reading-pairs { pair-id: pair-id }
      (merge pair-data { books-read-together: (+ (get books-read-together pair-data) u1) }))
    (ok true)))

(define-read-only (get-reader-info (reader principal))
  (map-get? readers { reader: reader }))

(define-read-only (get-pair-info (pair-id uint))
  (map-get? reading-pairs { pair-id: pair-id }))

(define-read-only (find-available-mentors (mentee-level uint))
  (ok u0))

;; book-recommendations.clar
;; Simple book recommendation system

(define-map book-catalog
  { book-id: uint }
  {
    title: (string-ascii 100),
    reading-level: uint,
    genre: (string-ascii 50),
    added-by: principal
  })

(define-data-var next-book-id uint u1)

(define-public (add-book (title (string-ascii 100)) (reading-level uint) (genre (string-ascii 50)))
  (let ((book-id (var-get next-book-id)))
    (asserts! (and (>= reading-level u1) (<= reading-level u10)) err-invalid-level)
    (map-set book-catalog { book-id: book-id } {
      title: title,
      reading-level: reading-level,
      genre: genre,
      added-by: tx-sender
    })
    (var-set next-book-id (+ book-id u1))
    (ok book-id)))

(define-read-only (get-book (book-id uint))
  (map-get? book-catalog { book-id: book-id }))

(define-read-only (recommend-books-for-level (target-level uint))
  (ok (list target-level)))
