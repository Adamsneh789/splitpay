;; SplitPay - Revenue Sharing Smart Contract

;; Store contract owner as constant
(define-constant CONTRACT_OWNER tx-sender)

;; Map to store payees for each split
;; Using composite key: split-id + payee-index
(define-map payees 
  {split-id: uint, payee-index: uint}
  {recipient: principal, percent: uint})

;; Map to store split metadata
(define-map splits
  uint
  {total-payees: uint, created-by: principal})

;; Counter for split IDs
(define-data-var split-count uint u0)

;; Constants
(define-constant BASIS_POINTS u10000) ;; 100% = 10000
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_MISMATCHED_LISTS (err u101))
(define-constant ERR_TOO_MANY_RECIPIENTS (err u102))
(define-constant ERR_INVALID_TOTAL (err u103))
(define-constant ERR_NO_FUNDS (err u104))
(define-constant ERR_SPLIT_NOT_FOUND (err u105))

;; Helper function to sum a list of uints
(define-private (sum-list (amounts (list 10 uint)))
  (fold + amounts u0))

;; Helper function to store payees using fold (non-recursive)
(define-private (store-payee-fold 
  (index uint) 
  (context {split-id: uint, recipients: (list 10 principal), percents: (list 10 uint), max-len: uint}))
  (if (< index (get max-len context))
    (let (
      (recipient (unwrap-panic (element-at? (get recipients context) index)))
      (percent (unwrap-panic (element-at? (get percents context) index))))
      (begin
        (map-set payees 
          {split-id: (get split-id context), payee-index: index}
          {recipient: recipient, percent: percent})
        context))
    context))

;; Admin creates a new split scheme
(define-public (create-split (recipients (list 10 principal)) (percents (list 10 uint)))
  (let (
    (recipients-len (len recipients))
    (percents-len (len percents))
    (total-percent (sum-list percents))
    (new-split-id (+ (var-get split-count) u1)))
    (begin
      ;; Validate caller is owner
      (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
      ;; Validate list lengths match
      (asserts! (is-eq recipients-len percents-len) ERR_MISMATCHED_LISTS)
      ;; Validate not too many recipients
      (asserts! (<= recipients-len u10) ERR_TOO_MANY_RECIPIENTS)
      ;; Validate recipients list is not empty
      (asserts! (> recipients-len u0) ERR_TOO_MANY_RECIPIENTS)
      ;; Validate total percentage equals 100%
      (asserts! (is-eq total-percent BASIS_POINTS) ERR_INVALID_TOTAL)
      
      ;; Store split metadata
      (map-set splits new-split-id 
        {total-payees: recipients-len, created-by: tx-sender})
      
      ;; Store each payee using fold to avoid recursion
      (fold store-payee-fold
            (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9)
            {split-id: new-split-id, recipients: recipients, percents: percents, max-len: recipients-len})
      
      ;; Update counter
      (var-set split-count new-split-id)
      (ok new-split-id))))

;; Distribute payment according to split scheme
(define-public (distribute-payment (split-id uint) (amount uint))
  (let (
    (split-info (unwrap! (map-get? splits split-id) ERR_SPLIT_NOT_FOUND))
    (total-payees (get total-payees split-info)))
    (begin
      ;; Validate amount
      (asserts! (> amount u0) ERR_NO_FUNDS)
      ;; Validate caller has sufficient balance
      (asserts! (>= (stx-get-balance tx-sender) amount) ERR_NO_FUNDS)
      
      ;; Validate and distribute to each payee
      (if (> total-payees u0)
        (match (map-get? payees {split-id: split-id, payee-index: u0})
          payee-0 (try! (stx-transfer? (/ (* amount (get percent payee-0)) BASIS_POINTS) 
                                       tx-sender (get recipient payee-0)))
          true)
        true)
      
      (if (> total-payees u1)
        (match (map-get? payees {split-id: split-id, payee-index: u1})
          payee-1 (try! (stx-transfer? (/ (* amount (get percent payee-1)) BASIS_POINTS) 
                                       tx-sender (get recipient payee-1)))
          true)
        true)
      
      (if (> total-payees u2)
        (match (map-get? payees {split-id: split-id, payee-index: u2})
          payee-2 (try! (stx-transfer? (/ (* amount (get percent payee-2)) BASIS_POINTS) 
                                       tx-sender (get recipient payee-2)))
          true)
        true)
      
      (if (> total-payees u3)
        (match (map-get? payees {split-id: split-id, payee-index: u3})
          payee-3 (try! (stx-transfer? (/ (* amount (get percent payee-3)) BASIS_POINTS) 
                                       tx-sender (get recipient payee-3)))
          true)
        true)
      
      (if (> total-payees u4)
        (match (map-get? payees {split-id: split-id, payee-index: u4})
          payee-4 (try! (stx-transfer? (/ (* amount (get percent payee-4)) BASIS_POINTS) 
                                       tx-sender (get recipient payee-4)))
          true)
        true)
      
      (ok {distributed: amount, split-id: split-id, payees: total-payees}))))

;; Read-only functions

;; Get split information
(define-read-only (get-split-info (split-id uint))
  (ok (map-get? splits split-id)))

;; Get payee information
(define-read-only (get-payee (split-id uint) (payee-index uint))
  (ok (map-get? payees {split-id: split-id, payee-index: payee-index})))

;; Get all payees for a split (returns list of optionals)
(define-read-only (get-all-payees (split-id uint))
  (ok (list 
    (map-get? payees {split-id: split-id, payee-index: u0})
    (map-get? payees {split-id: split-id, payee-index: u1})
    (map-get? payees {split-id: split-id, payee-index: u2})
    (map-get? payees {split-id: split-id, payee-index: u3})
    (map-get? payees {split-id: split-id, payee-index: u4})
    (map-get? payees {split-id: split-id, payee-index: u5})
    (map-get? payees {split-id: split-id, payee-index: u6})
    (map-get? payees {split-id: split-id, payee-index: u7})
    (map-get? payees {split-id: split-id, payee-index: u8})
    (map-get? payees {split-id: split-id, payee-index: u9}))))

;; Get contract owner
(define-read-only (get-contract-owner)
  (ok CONTRACT_OWNER))

;; Get total number of splits created
(define-read-only (get-split-count)
  (ok (var-get split-count)))

;; Calculate share for a given amount and percentage
(define-read-only (calculate-share (amount uint) (percent uint))
  (ok (/ (* amount percent) BASIS_POINTS)))

;; Get total percentage for a split (should equal BASIS_POINTS)
(define-read-only (get-split-total-percent (split-id uint))
  (match (map-get? splits split-id)
    split-info
    (ok (+ 
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u0})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u1})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u2})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u3})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u4})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u5})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u6})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u7})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u8})))
      (default-to u0 (get percent (map-get? payees {split-id: split-id, payee-index: u9})))))
    ERR_SPLIT_NOT_FOUND))

;; Check if a split is valid (percentages add up to 100%)
(define-read-only (is-split-valid (split-id uint))
  (match (get-split-total-percent split-id)
    total-percent (ok (is-eq total-percent BASIS_POINTS))
    error (ok false)))
