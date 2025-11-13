;; Library Resource Manager Contract
;; Manages book catalogs, lending, reading groups, and literacy programs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-book-unavailable (err u103))
(define-constant err-already-borrowed (err u104))
(define-constant err-not-borrowed (err u105))

;; Data Variables
(define-data-var next-book-id uint u1)
(define-data-var next-loan-id uint u1)
(define-data-var next-group-id uint u1)
(define-data-var next-program-id uint u1)
(define-data-var library-active bool true)

;; Book status
(define-constant status-available u1)
(define-constant status-borrowed u2)
(define-constant status-reserved u3)
(define-constant status-maintenance u4)

;; Genre categories
(define-constant genre-fiction u1)
(define-constant genre-nonfiction u2)
(define-constant genre-biography u3)
(define-constant genre-science u4)
(define-constant genre-history u5)
(define-constant genre-children u6)

;; Data Maps

;; Book catalog
(define-map books
  { book-id: uint }
  {
    title: (string-ascii 200),
    author: (string-ascii 100),
    isbn: (string-ascii 20),
    genre: uint,
    copies-total: uint,
    copies-available: uint,
    added-by: principal,
    added-at: uint
  }
)

;; Book loans
(define-map loans
  { loan-id: uint }
  {
    book-id: uint,
    borrower: principal,
    borrowed-at: uint,
    due-date: uint,
    returned-at: (optional uint),
    active: bool
  }
)

;; Reading groups
(define-map reading-groups
  { group-id: uint }
  {
    name: (string-ascii 100),
    organizer: principal,
    current-book: (optional uint),
    members: uint,
    meetings-held: uint,
    active: bool,
    created-at: uint
  }
)

;; Group memberships
(define-map group-members
  { group-id: uint, member: principal }
  { joined-at: uint, books-read: uint }
)

;; Literacy programs
(define-map literacy-programs
  { program-id: uint }
  {
    title: (string-ascii 100),
    coordinator: principal,
    participants: uint,
    books-distributed: uint,
    completion-rate: uint,
    active: bool,
    started-at: uint
  }
)

;; Program participants
(define-map program-participants
  { program-id: uint, participant: principal }
  {
    enrolled-at: uint,
    books-completed: uint,
    attendance: uint,
    completed: bool
  }
)

;; Book reviews
(define-map book-reviews
  { book-id: uint, reviewer: principal }
  {
    rating: uint,
    review-text: (string-ascii 500),
    review-date: uint
  }
)

;; User borrowing history
(define-map user-stats
  { user: principal }
  {
    total-borrowed: uint,
    currently-borrowed: uint,
    books-reviewed: uint,
    groups-joined: uint
  }
)

;; Read-only functions

(define-read-only (get-book (book-id uint))
  (map-get? books { book-id: book-id })
)

(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

(define-read-only (get-reading-group (group-id uint))
  (map-get? reading-groups { group-id: group-id })
)

(define-read-only (get-literacy-program (program-id uint))
  (map-get? literacy-programs { program-id: program-id })
)

(define-read-only (get-book-review (book-id uint) (reviewer principal))
  (map-get? book-reviews { book-id: book-id, reviewer: reviewer })
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-stats { user: user })
)

(define-read-only (get-group-member-info (group-id uint) (member principal))
  (map-get? group-members { group-id: group-id, member: member })
)

(define-read-only (get-program-participant-info (program-id uint) (participant principal))
  (map-get? program-participants { program-id: program-id, participant: participant })
)

(define-read-only (is-library-active)
  (var-get library-active)
)

;; Public functions

;; Add book to catalog
(define-public (add-book
  (title (string-ascii 200))
  (author (string-ascii 100))
  (isbn (string-ascii 20))
  (genre uint)
  (copies uint)
)
  (let
    (
      (book-id (var-get next-book-id))
    )
    (map-set books
      { book-id: book-id }
      {
        title: title,
        author: author,
        isbn: isbn,
        genre: genre,
        copies-total: copies,
        copies-available: copies,
        added-by: tx-sender,
        added-at: stacks-block-height
      }
    )
    (var-set next-book-id (+ book-id u1))
    (ok book-id)
  )
)

;; Borrow book
(define-public (borrow-book (book-id uint) (loan-duration uint))
  (let
    (
      (book (unwrap! (map-get? books { book-id: book-id }) err-not-found))
      (loan-id (var-get next-loan-id))
      (user-data (default-to
        { total-borrowed: u0, currently-borrowed: u0, books-reviewed: u0, groups-joined: u0 }
        (map-get? user-stats { user: tx-sender })
      ))
    )
    (asserts! (> (get copies-available book) u0) err-book-unavailable)
    
    ;; Create loan
    (map-set loans
      { loan-id: loan-id }
      {
        book-id: book-id,
        borrower: tx-sender,
        borrowed-at: stacks-block-height,
        due-date: (+ stacks-block-height loan-duration),
        returned-at: none,
        active: true
      }
    )
    
    ;; Update book availability
    (map-set books
      { book-id: book-id }
      (merge book { copies-available: (- (get copies-available book) u1) })
    )
    
    ;; Update user stats
    (map-set user-stats
      { user: tx-sender }
      (merge user-data {
        total-borrowed: (+ (get total-borrowed user-data) u1),
        currently-borrowed: (+ (get currently-borrowed user-data) u1)
      })
    )
    
    (var-set next-loan-id (+ loan-id u1))
    (ok loan-id)
  )
)

;; Return book
(define-public (return-book (loan-id uint))
  (let
    (
      (loan (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
      (book (unwrap! (map-get? books { book-id: (get book-id loan) }) err-not-found))
      (user-data (unwrap! (map-get? user-stats { user: tx-sender }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get borrower loan)) err-unauthorized)
    (asserts! (get active loan) err-not-borrowed)
    
    ;; Update loan
    (map-set loans
      { loan-id: loan-id }
      (merge loan {
        returned-at: (some stacks-block-height),
        active: false
      })
    )
    
    ;; Update book availability
    (map-set books
      { book-id: (get book-id loan) }
      (merge book { copies-available: (+ (get copies-available book) u1) })
    )
    
    ;; Update user stats
    (map-set user-stats
      { user: tx-sender }
      (merge user-data { currently-borrowed: (- (get currently-borrowed user-data) u1) })
    )
    
    (ok true)
  )
)

;; Create reading group
(define-public (create-reading-group (name (string-ascii 100)))
  (let
    (
      (group-id (var-get next-group-id))
      (user-data (default-to
        { total-borrowed: u0, currently-borrowed: u0, books-reviewed: u0, groups-joined: u0 }
        (map-get? user-stats { user: tx-sender })
      ))
    )
    (map-set reading-groups
      { group-id: group-id }
      {
        name: name,
        organizer: tx-sender,
        current-book: none,
        members: u1,
        meetings-held: u0,
        active: true,
        created-at: stacks-block-height
      }
    )
    
    ;; Add organizer as member
    (map-set group-members
      { group-id: group-id, member: tx-sender }
      { joined-at: stacks-block-height, books-read: u0 }
    )
    
    ;; Update user stats
    (map-set user-stats
      { user: tx-sender }
      (merge user-data { groups-joined: (+ (get groups-joined user-data) u1) })
    )
    
    (var-set next-group-id (+ group-id u1))
    (ok group-id)
  )
)

;; Join reading group
(define-public (join-reading-group (group-id uint))
  (let
    (
      (group (unwrap! (map-get? reading-groups { group-id: group-id }) err-not-found))
      (user-data (default-to
        { total-borrowed: u0, currently-borrowed: u0, books-reviewed: u0, groups-joined: u0 }
        (map-get? user-stats { user: tx-sender })
      ))
    )
    (asserts! (get active group) err-unauthorized)
    (asserts! (is-none (map-get? group-members { group-id: group-id, member: tx-sender })) err-already-borrowed)
    
    (map-set group-members
      { group-id: group-id, member: tx-sender }
      { joined-at: stacks-block-height, books-read: u0 }
    )
    
    (map-set reading-groups
      { group-id: group-id }
      (merge group { members: (+ (get members group) u1) })
    )
    
    (map-set user-stats
      { user: tx-sender }
      (merge user-data { groups-joined: (+ (get groups-joined user-data) u1) })
    )
    
    (ok true)
  )
)

;; Create literacy program
(define-public (create-literacy-program (title (string-ascii 100)))
  (let
    (
      (program-id (var-get next-program-id))
    )
    (map-set literacy-programs
      { program-id: program-id }
      {
        title: title,
        coordinator: tx-sender,
        participants: u0,
        books-distributed: u0,
        completion-rate: u0,
        active: true,
        started-at: stacks-block-height
      }
    )
    (var-set next-program-id (+ program-id u1))
    (ok program-id)
  )
)

;; Enroll in literacy program
(define-public (enroll-in-program (program-id uint))
  (let
    (
      (program (unwrap! (map-get? literacy-programs { program-id: program-id }) err-not-found))
    )
    (asserts! (get active program) err-unauthorized)
    (asserts! (is-none (map-get? program-participants { program-id: program-id, participant: tx-sender })) err-already-borrowed)
    
    (map-set program-participants
      { program-id: program-id, participant: tx-sender }
      {
        enrolled-at: stacks-block-height,
        books-completed: u0,
        attendance: u0,
        completed: false
      }
    )
    
    (map-set literacy-programs
      { program-id: program-id }
      (merge program { participants: (+ (get participants program) u1) })
    )
    
    (ok true)
  )
)

;; Review book
(define-public (review-book
  (book-id uint)
  (rating uint)
  (review-text (string-ascii 500))
)
  (let
    (
      (book (unwrap! (map-get? books { book-id: book-id }) err-not-found))
      (user-data (default-to
        { total-borrowed: u0, currently-borrowed: u0, books-reviewed: u0, groups-joined: u0 }
        (map-get? user-stats { user: tx-sender })
      ))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) err-unauthorized)
    
    (map-set book-reviews
      { book-id: book-id, reviewer: tx-sender }
      {
        rating: rating,
        review-text: review-text,
        review-date: stacks-block-height
      }
    )
    
    (map-set user-stats
      { user: tx-sender }
      (merge user-data { books-reviewed: (+ (get books-reviewed user-data) u1) })
    )
    
    (ok true)
  )
)

;; Record meeting
(define-public (record-group-meeting (group-id uint))
  (let
    (
      (group (unwrap! (map-get? reading-groups { group-id: group-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get organizer group)) err-unauthorized)
    (map-set reading-groups
      { group-id: group-id }
      (merge group { meetings-held: (+ (get meetings-held group) u1) })
    )
    (ok true)
  )
)

;; Set current book for group
(define-public (set-group-book (group-id uint) (book-id uint))
  (let
    (
      (group (unwrap! (map-get? reading-groups { group-id: group-id }) err-not-found))
      (book (unwrap! (map-get? books { book-id: book-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get organizer group)) err-unauthorized)
    (map-set reading-groups
      { group-id: group-id }
      (merge group { current-book: (some book-id) })
    )
    (ok true)
  )
)

;; Toggle library status
(define-public (toggle-library-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set library-active (not (var-get library-active)))
    (ok (var-get library-active))
  )
)
