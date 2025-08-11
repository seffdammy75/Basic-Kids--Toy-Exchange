;; Basic Kids' Toy Exchange Contract
;; Enables toy listing, age appropriateness, and safety condition tracking

(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_CONDITION (err u400))

(define-data-var next-toy-id uint u1)

(define-map toys
  uint
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    min-age: uint,
    max-age: uint,
    condition: (string-ascii 20),
    available: bool,
    listed-at: uint
  }
)

(define-map user-toys principal (list 50 uint))

(define-private (is-valid-condition (condition (string-ascii 20)))
  (or
    (is-eq condition "excellent")
    (is-eq condition "good")
    (is-eq condition "fair")))

(define-public (list-toy (name (string-ascii 100))
                        (description (string-ascii 500))
                        (min-age uint)
                        (max-age uint)
                        (condition (string-ascii 20)))
  (let ((toy-id (var-get next-toy-id))
        (caller tx-sender))
    (asserts! (is-valid-condition condition) ERR_INVALID_CONDITION)
    (asserts! (<= min-age max-age) ERR_INVALID_CONDITION)

    (map-set toys toy-id {
      owner: caller,
      name: name,
      description: description,
      min-age: min-age,
      max-age: max-age,
      condition: condition,
      available: true,
      listed-at: stacks-block-height
    })

    (map-set user-toys caller
      (unwrap-panic (as-max-len?
        (append (default-to (list) (map-get? user-toys caller)) toy-id)
        u50)))

    (var-set next-toy-id (+ toy-id u1))
    (ok toy-id)))

(define-public (update-availability (toy-id uint) (available bool))
  (let ((toy (unwrap! (map-get? toys toy-id) ERR_NOT_FOUND)))
    (asserts! (is-eq (get owner toy) tx-sender) ERR_UNAUTHORIZED)

    (map-set toys toy-id (merge toy { available: available }))
    (ok true)))

(define-read-only (get-toy (toy-id uint))
  (map-get? toys toy-id))

(define-read-only (get-user-toys (user principal))
  (default-to (list) (map-get? user-toys user)))

(define-read-only (get-toys-for-age (child-age uint))
  (get-available-toys))

(define-read-only (get-available-toys)
  (fold append-if-available
        (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20)
        (list)))

(define-private (append-if-available (toy-id uint)
                                    (acc (list 20 {owner: principal, name: (string-ascii 100), description: (string-ascii 500), min-age: uint, max-age: uint, condition: (string-ascii 20), available: bool, listed-at: uint})))
  (if (>= toy-id (var-get next-toy-id))
    acc
    (match (map-get? toys toy-id)
      toy (if (get available toy)
            (unwrap-panic (as-max-len? (append acc toy) u20))
            acc)
      acc)))

(define-read-only (get-total-toys)
  (- (var-get next-toy-id) u1))
