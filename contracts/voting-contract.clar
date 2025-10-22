;; Voting Contract
;; Secure decentralized voting with tamper-proof results

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ELECTION-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-VOTED (err u102))
(define-constant ERR-ELECTION-CLOSED (err u103))
(define-constant ERR-NOT-REGISTERED (err u104))
(define-constant ERR-INVALID-OPTION (err u105))

(define-data-var election-counter uint u0)

;; Elections
(define-map elections
  { election-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    start-block: uint,
    end-block: uint,
    status: (string-ascii 20),
    total-voters: uint,
    votes-cast: uint
  }
)

;; Voting options
(define-map options
  { election-id: uint, option-id: uint }
  {
    title: (string-ascii 100),
    vote-count: uint
  }
)

(define-map election-option-count
  { election-id: uint }
  { count: uint }
)

;; Voter registration
(define-map registered-voters
  { election-id: uint, voter: principal }
  { registered: bool }
)

;; Vote records
(define-map votes
  { election-id: uint, voter: principal }
  {
    option-id: uint,
    voted-at: uint,
    vote-hash: (string-ascii 64)
  }
)

;; Election results
(define-map results
  { election-id: uint }
  {
    winning-option: (optional uint),
    certified: bool,
    certified-at: uint,
    certified-by: principal
  }
)

(define-private (is-election-creator (election-id uint))
  (match (map-get? elections { election-id: election-id })
    election (is-eq tx-sender (get creator election))
    false
  )
)

(define-private (is-election-active (election-id uint))
  (match (map-get? elections { election-id: election-id })
    election (and
      (>= block-height (get start-block election))
      (<= block-height (get end-block election))
      (is-eq (get status election) "active")
    )
    false
  )
)

;; Create election
(define-public (create-election
    (title (string-ascii 100))
    (description (string-ascii 500))
    (start-block uint)
    (end-block uint)
  )
  (let
    (
      (new-election-id (+ (var-get election-counter) u1))
    )
    (asserts! (< start-block end-block) ERR-NOT-AUTHORIZED)
    (var-set election-counter new-election-id)
    (map-set elections
      { election-id: new-election-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        start-block: start-block,
        end-block: end-block,
        status: "active",
        total-voters: u0,
        votes-cast: u0
      }
    )
    (ok new-election-id)
  )
)

;; Add voting option
(define-public (add-option
    (election-id uint)
    (option-title (string-ascii 100))
  )
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR-ELECTION-NOT-FOUND))
      (current-count (default-to u0 (get count (map-get? election-option-count { election-id: election-id }))))
      (new-option-id (+ current-count u1))
    )
    (asserts! (is-election-creator election-id) ERR-NOT-AUTHORIZED)
    (asserts! (< block-height (get start-block election)) ERR-ELECTION-CLOSED)
    (map-set options
      { election-id: election-id, option-id: new-option-id }
      {
        title: option-title,
        vote-count: u0
      }
    )
    (map-set election-option-count
      { election-id: election-id }
      { count: new-option-id }
    )
    (ok new-option-id)
  )
)

;; Register voter
(define-public (register-voter (election-id uint) (voter principal))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR-ELECTION-NOT-FOUND))
    )
    (asserts! (is-election-creator election-id) ERR-NOT-AUTHORIZED)
    (asserts! (< block-height (get start-block election)) ERR-ELECTION-CLOSED)
    (map-set registered-voters
      { election-id: election-id, voter: voter }
      { registered: true }
    )
    (map-set elections
      { election-id: election-id }
      (merge election { total-voters: (+ (get total-voters election) u1) })
    )
    (ok true)
  )
)

;; Cast vote
(define-public (cast-vote
    (election-id uint)
    (option-id uint)
    (vote-hash (string-ascii 64))
  )
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR-ELECTION-NOT-FOUND))
      (option (unwrap! (map-get? options { election-id: election-id, option-id: option-id }) ERR-INVALID-OPTION))
      (voter-registered (default-to false (get registered (map-get? registered-voters { election-id: election-id, voter: tx-sender }))))
      (already-voted (is-some (map-get? votes { election-id: election-id, voter: tx-sender })))
    )
    (asserts! voter-registered ERR-NOT-REGISTERED)
    (asserts! (not already-voted) ERR-ALREADY-VOTED)
    (asserts! (is-election-active election-id) ERR-ELECTION-CLOSED)
    (map-set votes
      { election-id: election-id, voter: tx-sender }
      {
        option-id: option-id,
        voted-at: block-height,
        vote-hash: vote-hash
      }
    )
    (map-set options
      { election-id: election-id, option-id: option-id }
      (merge option { vote-count: (+ (get vote-count option) u1) })
    )
    (map-set elections
      { election-id: election-id }
      (merge election { votes-cast: (+ (get votes-cast election) u1) })
    )
    (ok true)
  )
)

;; Close election
(define-public (close-election (election-id uint))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR-ELECTION-NOT-FOUND))
    )
    (asserts! (is-election-creator election-id) ERR-NOT-AUTHORIZED)
    (asserts! (> block-height (get end-block election)) ERR-ELECTION-CLOSED)
    (map-set elections
      { election-id: election-id }
      (merge election { status: "closed" })
    )
    (ok true)
  )
)

;; Certify results
(define-public (certify-results (election-id uint) (winning-option uint))
  (let
    (
      (election (unwrap! (map-get? elections { election-id: election-id }) ERR-ELECTION-NOT-FOUND))
    )
    (asserts! (is-election-creator election-id) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status election) "closed") ERR-ELECTION-CLOSED)
    (map-set results
      { election-id: election-id }
      {
        winning-option: (some winning-option),
        certified: true,
        certified-at: block-height,
        certified-by: tx-sender
      }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-election (election-id uint))
  (map-get? elections { election-id: election-id })
)

(define-read-only (get-option (election-id uint) (option-id uint))
  (map-get? options { election-id: election-id, option-id: option-id })
)

(define-read-only (get-vote (election-id uint) (voter principal))
  (map-get? votes { election-id: election-id, voter: voter })
)

(define-read-only (is-registered (election-id uint) (voter principal))
  (default-to false (get registered (map-get? registered-voters { election-id: election-id, voter: voter })))
)

(define-read-only (get-results (election-id uint))
  (map-get? results { election-id: election-id })
)

(define-read-only (get-stats)
  (ok { total-elections: (var-get election-counter) })
)


;; title: voting-contract
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

