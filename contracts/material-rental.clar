(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_BOOK_UNAVAILABLE (err u400))
(define-constant ERR_INVALID_CONDITION (err u402))

(define-constant SEMESTER_BLOCKS u4320) ;; ~30 days in blocks
(define-constant LATE_FEE_PER_BLOCK u100) ;; STX microunits

;; Book conditions: 1=excellent, 2=good, 3=fair, 4=poor
(define-data-var next-book-id uint u1)

(define-map books
  { book-id: uint }
  {
    title: (string-ascii 100),
    author: (string-ascii 100),
    isbn: (string-ascii 20),
    owner: principal,
    condition: uint,
    available: bool
  })

(define-map rentals
  { book-id: uint }
  {
    renter: principal,
    due-block: uint,
    rental-block: uint
  })

(define-public (list-book (title (string-ascii 100)) (author (string-ascii 100))
                         (isbn (string-ascii 20)) (condition uint))
  (let ((book-id (var-get next-book-id)))
    (asserts! (and (>= condition u1) (<= condition u4)) ERR_INVALID_CONDITION)
    (map-set books
      { book-id: book-id }
      {
        title: title,
        author: author,
        isbn: isbn,
        owner: tx-sender,
        condition: condition,
        available: true
      })
    (var-set next-book-id (+ book-id u1))
    (ok book-id)))

(define-public (rent-book (book-id uint))
  (let ((book (unwrap! (map-get? books { book-id: book-id }) ERR_NOT_FOUND))
        (due-block (+ stacks-block-height SEMESTER_BLOCKS)))
    (asserts! (get available book) ERR_BOOK_UNAVAILABLE)
    (map-set books
      { book-id: book-id }
      (merge book { available: false }))
    (map-set rentals
      { book-id: book-id }
      {
        renter: tx-sender,
        due-block: due-block,
        rental-block: stacks-block-height
      })
    (ok due-block)))

(define-public (return-book (book-id uint))
  (let ((book (unwrap! (map-get? books { book-id: book-id }) ERR_NOT_FOUND))
        (rental (unwrap! (map-get? rentals { book-id: book-id }) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get renter rental)) ERR_UNAUTHORIZED)
    (map-set books
      { book-id: book-id }
      (merge book { available: true }))
    (map-delete rentals { book-id: book-id })
    (ok true)))

(define-public (calculate-late-fee (book-id uint))
  (let ((rental (unwrap! (map-get? rentals { book-id: book-id }) ERR_NOT_FOUND)))
    (if (> stacks-block-height (get due-block rental))
        (ok (* (- stacks-block-height (get due-block rental)) LATE_FEE_PER_BLOCK))
        (ok u0))))

(define-read-only (get-book (book-id uint))
  (map-get? books { book-id: book-id }))

(define-read-only (get-rental (book-id uint))
  (map-get? rentals { book-id: book-id }))

(define-read-only (is-book-available (book-id uint))
  (match (map-get? books { book-id: book-id })
    book (get available book)
    false))
