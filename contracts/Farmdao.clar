(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ALREADY_MEMBER (err u101))
(define-constant ERR_NOT_MEMBER (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u104))
(define-constant ERR_PROPOSAL_EXPIRED (err u105))
(define-constant ERR_ALREADY_VOTED (err u106))
(define-constant ERR_INVALID_AMOUNT (err u107))
(define-constant ERR_ORDER_NOT_FOUND (err u108))
(define-constant ERR_ORDER_CLOSED (err u109))
(define-constant ERR_SALE_NOT_FOUND (err u110))
(define-constant ERR_INSUFFICIENT_STOCK (err u111))
(define-constant ERR_INVALID_REPUTATION_DECAY (err u112))
(define-constant ERR_REPUTATION_COOLDOWN (err u113))
(define-constant ERR_RESOURCE_NOT_FOUND (err u114))
(define-constant ERR_RESOURCE_NOT_AVAILABLE (err u115))
(define-constant ERR_INSUFFICIENT_DEPOSIT (err u116))
(define-constant ERR_NOT_BORROWER (err u117))
(define-constant ERR_RESOURCE_OVERDUE (err u118))
(define-constant ERR_RESOURCE_ALREADY_RETURNED (err u119))

(define-data-var next-proposal-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var next-sale-id uint u1)
(define-data-var dao-treasury uint u0)
(define-data-var reputation-decay-rate uint u10)
(define-data-var reputation-bonus-multiplier uint u150)
(define-data-var next-resource-id uint u1)
(define-data-var resource-sharing-fee uint u5)

(define-map members principal 
  {
    stake: uint,
    joined-at: uint,
    voting-power: uint
  }
)

(define-map member-reputation principal
  {
    reputation-score: uint,
    proposals-created: uint,
    votes-cast: uint,
    orders-participated: uint,
    last-activity: uint,
    activity-streak: uint,
    total-contributions: uint,
    reputation-multiplier: uint
  }
)

(define-map proposals uint
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 20),
    amount: uint,
    recipient: (optional principal),
    votes-for: uint,
    votes-against: uint,
    expires-at: uint,
    executed: bool
  }
)

(define-map proposal-votes {proposal-id: uint, voter: principal} bool)

(define-map collective-orders uint
  {
    creator: principal,
    item: (string-ascii 100),
    target-quantity: uint,
    current-quantity: uint,
    price-per-unit: uint,
    deadline: uint,
    status: (string-ascii 20)
  }
)

(define-map order-participants {order-id: uint, participant: principal} uint)

(define-map farm-sales uint
  {
    seller: principal,
    item: (string-ascii 100),
    quantity: uint,
    price-per-unit: uint,
    available: uint,
    created-at: uint
  }
)

(define-map sale-purchases {sale-id: uint, buyer: principal} uint)

(define-map shared-resources uint
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 300),
    category: (string-ascii 50),
    daily-rate: uint,
    deposit-required: uint,
    available: bool,
    condition: (string-ascii 20),
    location: (string-ascii 100),
    created-at: uint
  }
)

(define-map resource-loans uint
  {
    resource-id: uint,
    borrower: principal,
    start-date: uint,
    end-date: uint,
    daily-rate: uint,
    deposit-paid: uint,
    total-cost: uint,
    returned: bool,
    condition-on-return: (string-ascii 20),
    late-fee-paid: uint
  }
)

(define-map resource-reviews {resource-id: uint, reviewer: principal}
  {
    rating: uint,
    review: (string-ascii 200),
    created-at: uint
  }
)

(define-public (join-dao (stake-amount uint))
  (let (
    (member-data (map-get? members tx-sender))
  )
    (asserts! (is-none member-data) ERR_ALREADY_MEMBER)
    (asserts! (> stake-amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    (var-set dao-treasury (+ (var-get dao-treasury) stake-amount))
    (map-set members tx-sender {
      stake: stake-amount,
      joined-at: stacks-block-height,
      voting-power: stake-amount
    })
    (map-set member-reputation tx-sender {
      reputation-score: u100,
      proposals-created: u0,
      votes-cast: u0,
      orders-participated: u0,
      last-activity: stacks-block-height,
      activity-streak: u1,
      total-contributions: u0,
      reputation-multiplier: u100
    })
    (ok true)
  )
)

(define-public (increase-stake (additional-amount uint))
  (let (
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
  )
    (asserts! (> additional-amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? additional-amount tx-sender (as-contract tx-sender)))
    (var-set dao-treasury (+ (var-get dao-treasury) additional-amount))
    (map-set members tx-sender {
      stake: (+ (get stake member-data) additional-amount),
      joined-at: (get joined-at member-data),
      voting-power: (+ (get voting-power member-data) additional-amount)
    })
    (ok true)
  )
)

(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (proposal-type (string-ascii 20)) (amount uint) (recipient (optional principal)))
  (let (
    (proposal-id (var-get next-proposal-id))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
  )
    (map-set proposals proposal-id {
      proposer: tx-sender,
      title: title,
      description: description,
      proposal-type: proposal-type,
      amount: amount,
      recipient: recipient,
      votes-for: u0,
      votes-against: u0,
      expires-at: (+ stacks-block-height u1440),
      executed: false
    })
    (var-set next-proposal-id (+ proposal-id u1))
    (unwrap-panic (update-member-activity tx-sender "proposal" u20))
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
    (vote-key {proposal-id: proposal-id, voter: tx-sender})
    (dynamic-voting-power (calculate-dynamic-voting-power tx-sender))
  )
    (asserts! (< stacks-block-height (get expires-at proposal)) ERR_PROPOSAL_EXPIRED)
    (asserts! (is-none (map-get? proposal-votes vote-key)) ERR_ALREADY_VOTED)
    (map-set proposal-votes vote-key true)
    (if vote-for
      (map-set proposals proposal-id (merge proposal {votes-for: (+ (get votes-for proposal) dynamic-voting-power)}))
      (map-set proposals proposal-id (merge proposal {votes-against: (+ (get votes-against proposal) dynamic-voting-power)}))
    )
    (unwrap-panic (update-member-activity tx-sender "vote" u10))
    (ok true)
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
  )
    (asserts! (>= stacks-block-height (get expires-at proposal)) ERR_PROPOSAL_EXPIRED)
    (asserts! (not (get executed proposal)) ERR_PROPOSAL_EXPIRED)
    (asserts! (> (get votes-for proposal) (get votes-against proposal)) ERR_NOT_AUTHORIZED)
    (if (is-eq (get proposal-type proposal) "treasury")
      (begin
        (asserts! (<= (get amount proposal) (var-get dao-treasury)) ERR_INSUFFICIENT_FUNDS)
        (try! (as-contract (stx-transfer? (get amount proposal) tx-sender (unwrap! (get recipient proposal) ERR_NOT_AUTHORIZED))))
        (var-set dao-treasury (- (var-get dao-treasury) (get amount proposal)))
      )
      true
    )
    (map-set proposals proposal-id (merge proposal {executed: true}))
    (ok true)
  )
)

(define-public (create-collective-order (item (string-ascii 100)) (target-quantity uint) (price-per-unit uint) (deadline uint))
  (let (
    (order-id (var-get next-order-id))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
  )
    (asserts! (> target-quantity u0) ERR_INVALID_AMOUNT)
    (asserts! (> price-per-unit u0) ERR_INVALID_AMOUNT)
    (asserts! (> deadline stacks-block-height) ERR_PROPOSAL_EXPIRED)
    (map-set collective-orders order-id {
      creator: tx-sender,
      item: item,
      target-quantity: target-quantity,
      current-quantity: u0,
      price-per-unit: price-per-unit,
      deadline: deadline,
      status: "open"
    })
    (var-set next-order-id (+ order-id u1))
    (ok order-id)
  )
)

(define-public (join-collective-order (order-id uint) (quantity uint))
  (let (
    (order (unwrap! (map-get? collective-orders order-id) ERR_ORDER_NOT_FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
    (participant-key {order-id: order-id, participant: tx-sender})
    (current-participation (default-to u0 (map-get? order-participants participant-key)))
    (total-cost (* quantity (get price-per-unit order)))
  )
    (asserts! (is-eq (get status order) "open") ERR_ORDER_CLOSED)
    (asserts! (< stacks-block-height (get deadline order)) ERR_PROPOSAL_EXPIRED)
    (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
    (asserts! (<= (+ (get current-quantity order) quantity) (get target-quantity order)) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    (map-set order-participants participant-key (+ current-participation quantity))
    (map-set collective-orders order-id (merge order {
      current-quantity: (+ (get current-quantity order) quantity)
    }))
    (if (is-eq (+ (get current-quantity order) quantity) (get target-quantity order))
      (map-set collective-orders order-id (merge order {status: "completed"}))
      true
    )
    (unwrap-panic (update-member-activity tx-sender "order" u5))
    (ok true)
  )
)

(define-public (create-farm-sale (item (string-ascii 100)) (quantity uint) (price-per-unit uint))
  (let (
    (sale-id (var-get next-sale-id))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
  )
    (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
    (asserts! (> price-per-unit u0) ERR_INVALID_AMOUNT)
    (map-set farm-sales sale-id {
      seller: tx-sender,
      item: item,
      quantity: quantity,
      price-per-unit: price-per-unit,
      available: quantity,
      created-at: stacks-block-height
    })
    (var-set next-sale-id (+ sale-id u1))
    (ok sale-id)
  )
)

(define-public (purchase-from-sale (sale-id uint) (quantity uint))
  (let (
    (sale (unwrap! (map-get? farm-sales sale-id) ERR_SALE_NOT_FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
    (purchase-key {sale-id: sale-id, buyer: tx-sender})
    (current-purchases (default-to u0 (map-get? sale-purchases purchase-key)))
    (total-cost (* quantity (get price-per-unit sale)))
  )
    (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
    (asserts! (<= quantity (get available sale)) ERR_INSUFFICIENT_STOCK)
    (try! (stx-transfer? total-cost tx-sender (get seller sale)))
    (map-set sale-purchases purchase-key (+ current-purchases quantity))
    (map-set farm-sales sale-id (merge sale {
      available: (- (get available sale) quantity)
    }))
    (ok true)
  )
)

(define-public (list-resource (name (string-ascii 100)) (description (string-ascii 300)) (category (string-ascii 50)) (daily-rate uint) (deposit-required uint) (condition (string-ascii 20)) (location (string-ascii 100)))
  (let (
    (resource-id (var-get next-resource-id))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
  )
    (asserts! (> daily-rate u0) ERR_INVALID_AMOUNT)
    (asserts! (> deposit-required u0) ERR_INVALID_AMOUNT)
    (map-set shared-resources resource-id {
      owner: tx-sender,
      name: name,
      description: description,
      category: category,
      daily-rate: daily-rate,
      deposit-required: deposit-required,
      available: true,
      condition: condition,
      location: location,
      created-at: stacks-block-height
    })
    (var-set next-resource-id (+ resource-id u1))
    (unwrap-panic (update-member-activity tx-sender "resource" u15))
    (ok resource-id)
  )
)

(define-public (borrow-resource (resource-id uint) (days uint))
  (let (
    (resource (unwrap! (map-get? shared-resources resource-id) ERR_RESOURCE_NOT_FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
    (loan-id resource-id)
    (total-rental-cost (* (get daily-rate resource) days))
    (total-cost (+ total-rental-cost (get deposit-required resource)))
    (sharing-fee (/ (* total-rental-cost (var-get resource-sharing-fee)) u100))
    (end-date (+ stacks-block-height (* days u144)))
  )
    (asserts! (get available resource) ERR_RESOURCE_NOT_AVAILABLE)
    (asserts! (not (is-eq tx-sender (get owner resource))) ERR_NOT_AUTHORIZED)
    (asserts! (> days u0) ERR_INVALID_AMOUNT)
    (asserts! (<= days u30) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? (- total-rental-cost sharing-fee) tx-sender (get owner resource))))
    (var-set dao-treasury (+ (var-get dao-treasury) sharing-fee))
    (map-set shared-resources resource-id (merge resource {available: false}))
    (map-set resource-loans loan-id {
      resource-id: resource-id,
      borrower: tx-sender,
      start-date: stacks-block-height,
      end-date: end-date,
      daily-rate: (get daily-rate resource),
      deposit-paid: (get deposit-required resource),
      total-cost: total-cost,
      returned: false,
      condition-on-return: "pending",
      late-fee-paid: u0
    })
    (unwrap-panic (update-member-activity tx-sender "borrow" u10))
    (ok loan-id)
  )
)

(define-public (return-resource (loan-id uint) (condition-returned (string-ascii 20)))
  (let (
    (loan (unwrap! (map-get? resource-loans loan-id) ERR_RESOURCE_NOT_FOUND))
    (resource (unwrap! (map-get? shared-resources (get resource-id loan)) ERR_RESOURCE_NOT_FOUND))
    (days-overdue (if (> stacks-block-height (get end-date loan)) (/ (- stacks-block-height (get end-date loan)) u144) u0))
    (late-fee (if (> days-overdue u0) (* days-overdue (get daily-rate loan)) u0))
    (deposit-return (if (> late-fee u0) (max-uint (- (get deposit-paid loan) late-fee) u0) (get deposit-paid loan)))
  )
    (asserts! (is-eq tx-sender (get borrower loan)) ERR_NOT_BORROWER)
    (asserts! (not (get returned loan)) ERR_RESOURCE_ALREADY_RETURNED)
    (if (> late-fee u0)
      (try! (stx-transfer? late-fee tx-sender (get owner resource)))
      true
    )
    (try! (as-contract (stx-transfer? deposit-return tx-sender tx-sender)))
    (map-set resource-loans loan-id (merge loan {
      returned: true,
      condition-on-return: condition-returned,
      late-fee-paid: late-fee
    }))
    (map-set shared-resources (get resource-id loan) (merge resource {available: true}))
    (unwrap-panic (update-member-activity tx-sender "return" u5))
    (ok deposit-return)
  )
)

(define-public (review-resource (resource-id uint) (rating uint) (review (string-ascii 200)))
  (let (
    (resource (unwrap! (map-get? shared-resources resource-id) ERR_RESOURCE_NOT_FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
    (review-key {resource-id: resource-id, reviewer: tx-sender})
  )
    (asserts! (<= rating u5) ERR_INVALID_AMOUNT)
    (asserts! (> rating u0) ERR_INVALID_AMOUNT)
    (map-set resource-reviews review-key {
      rating: rating,
      review: review,
      created-at: stacks-block-height
    })
    (unwrap-panic (update-member-activity tx-sender "review" u3))
    (ok true)
  )
)

(define-public (update-resource-availability (resource-id uint) (available bool))
  (let (
    (resource (unwrap! (map-get? shared-resources resource-id) ERR_RESOURCE_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner resource)) ERR_NOT_AUTHORIZED)
    (map-set shared-resources resource-id (merge resource {available: available}))
    (ok true)
  )
)

(define-public (update-resource-pricing (resource-id uint) (new-daily-rate uint) (new-deposit uint))
  (let (
    (resource (unwrap! (map-get? shared-resources resource-id) ERR_RESOURCE_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner resource)) ERR_NOT_AUTHORIZED)
    (asserts! (get available resource) ERR_RESOURCE_NOT_AVAILABLE)
    (asserts! (> new-daily-rate u0) ERR_INVALID_AMOUNT)
    (asserts! (> new-deposit u0) ERR_INVALID_AMOUNT)
    (map-set shared-resources resource-id (merge resource {
      daily-rate: new-daily-rate,
      deposit-required: new-deposit
    }))
    (ok true)
  )
)

(define-private (min-uint (a uint) (b uint))
  (if (< a b) a b)
)

(define-private (max-uint (a uint) (b uint))
  (if (> a b) a b)
)

(define-private (update-member-activity (member principal) (activity-type (string-ascii 20)) (points uint))
  (let (
    (current-rep (default-to {
      reputation-score: u100,
      proposals-created: u0,
      votes-cast: u0,
      orders-participated: u0,
      last-activity: u0,
      activity-streak: u0,
      total-contributions: u0,
      reputation-multiplier: u100
    } (map-get? member-reputation member)))
    (time-diff (- stacks-block-height (get last-activity current-rep)))
    (streak-bonus (if (< time-diff u144) (+ (get activity-streak current-rep) u1) u1))
    (new-score (+ (get reputation-score current-rep) points))
    (new-multiplier (calculate-reputation-multiplier member streak-bonus))
  )
    (map-set member-reputation member {
      reputation-score: new-score,
      proposals-created: (if (is-eq activity-type "proposal") (+ (get proposals-created current-rep) u1) (get proposals-created current-rep)),
      votes-cast: (if (is-eq activity-type "vote") (+ (get votes-cast current-rep) u1) (get votes-cast current-rep)),
      orders-participated: (if (is-eq activity-type "order") (+ (get orders-participated current-rep) u1) (get orders-participated current-rep)),
      last-activity: stacks-block-height,
      activity-streak: streak-bonus,
      total-contributions: (+ (get total-contributions current-rep) points),
      reputation-multiplier: new-multiplier
    })
    (ok true)
  )
)

(define-private (calculate-reputation-multiplier (member principal) (streak uint))
  (let (
    (base-multiplier u100)
    (streak-bonus (if (> streak u10) u50 (/ (* streak u5) u1)))
    (activity-bonus (get-activity-bonus member))
  )
    (min-uint (+ base-multiplier streak-bonus activity-bonus) u200)
  )
)

(define-private (get-activity-bonus (member principal))
  (let (
    (rep-data (default-to {
      reputation-score: u100,
      proposals-created: u0,
      votes-cast: u0,
      orders-participated: u0,
      last-activity: u0,
      activity-streak: u0,
      total-contributions: u0,
      reputation-multiplier: u100
    } (map-get? member-reputation member)))
    (proposal-bonus (min-uint (* (get proposals-created rep-data) u5) u30))
    (vote-bonus (min-uint (* (get votes-cast rep-data) u2) u20))
    (order-bonus (min-uint (* (get orders-participated rep-data) u3) u25))
  )
    (+ proposal-bonus vote-bonus order-bonus)
  )
)

(define-private (apply-reputation-decay (member principal))
  (let (
    (current-rep (default-to {
      reputation-score: u100,
      proposals-created: u0,
      votes-cast: u0,
      orders-participated: u0,
      last-activity: u0,
      activity-streak: u0,
      total-contributions: u0,
      reputation-multiplier: u100
    } (map-get? member-reputation member)))
    (time-diff (- stacks-block-height (get last-activity current-rep)))
    (decay-amount (/ (* (get reputation-score current-rep) (var-get reputation-decay-rate)) u100))
    (new-score (if (> time-diff u1440) (max-uint (- (get reputation-score current-rep) decay-amount) u50) (get reputation-score current-rep)))
  )
    (if (> time-diff u1440)
      (map-set member-reputation member (merge current-rep {
        reputation-score: new-score,
        activity-streak: u0,
        reputation-multiplier: u100
      }))
      true
    )
    (ok true)
  )
)

(define-public (update-reputation-settings (decay-rate uint) (bonus-multiplier uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= decay-rate u50) ERR_INVALID_REPUTATION_DECAY)
    (asserts! (<= bonus-multiplier u300) ERR_INVALID_REPUTATION_DECAY)
    (var-set reputation-decay-rate decay-rate)
    (var-set reputation-bonus-multiplier bonus-multiplier)
    (ok true)
  )
)

(define-public (claim-reputation-bonus)
  (let (
    (member-data (unwrap! (map-get? members tx-sender) ERR_NOT_MEMBER))
    (rep-data (default-to {
      reputation-score: u100,
      proposals-created: u0,
      votes-cast: u0,
      orders-participated: u0,
      last-activity: u0,
      activity-streak: u0,
      total-contributions: u0,
      reputation-multiplier: u100
    } (map-get? member-reputation tx-sender)))
    (time-since-last (- stacks-block-height (get last-activity rep-data)))
    (bonus-amount (/ (* (get reputation-score rep-data) (var-get reputation-bonus-multiplier)) u10000))
  )
    (asserts! (> time-since-last u1440) ERR_REPUTATION_COOLDOWN)
    (asserts! (> (get activity-streak rep-data) u5) ERR_NOT_AUTHORIZED)
    (unwrap-panic (as-contract (stx-transfer? bonus-amount tx-sender tx-sender)))
    (unwrap-panic (update-member-activity tx-sender "bonus" u0))
    (ok bonus-amount)
  )
)

(define-read-only (calculate-dynamic-voting-power (member principal))
  (let (
    (member-data (default-to {stake: u0, joined-at: u0, voting-power: u0} (map-get? members member)))
    (rep-data (default-to {
      reputation-score: u100,
      proposals-created: u0,
      votes-cast: u0,
      orders-participated: u0,
      last-activity: u0,
      activity-streak: u0,
      total-contributions: u0,
      reputation-multiplier: u100
    } (map-get? member-reputation member)))
    (base-power (get voting-power member-data))
    (reputation-modifier (/ (* base-power (get reputation-multiplier rep-data)) u100))
  )
    (+ base-power reputation-modifier)
  )
)

(define-read-only (get-member (member principal))
  (map-get? members member)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-collective-order (order-id uint))
  (map-get? collective-orders order-id)
)

(define-read-only (get-farm-sale (sale-id uint))
  (map-get? farm-sales sale-id)
)

(define-read-only (get-dao-treasury)
  (var-get dao-treasury)
)

(define-read-only (get-order-participation (order-id uint) (participant principal))
  (map-get? order-participants {order-id: order-id, participant: participant})
)

(define-read-only (get-sale-purchases (sale-id uint) (buyer principal))
  (map-get? sale-purchases {sale-id: sale-id, buyer: buyer})
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? proposal-votes {proposal-id: proposal-id, voter: voter}))
)

(define-read-only (get-member-reputation (member principal))
  (map-get? member-reputation member)
)

(define-read-only (get-reputation-settings)
  {
    decay-rate: (var-get reputation-decay-rate),
    bonus-multiplier: (var-get reputation-bonus-multiplier)
  }
)

(define-read-only (get-member-activity-summary (member principal))
  (let (
    (rep-data (default-to {
      reputation-score: u100,
      proposals-created: u0,
      votes-cast: u0,
      orders-participated: u0,
      last-activity: u0,
      activity-streak: u0,
      total-contributions: u0,
      reputation-multiplier: u100
    } (map-get? member-reputation member)))
    (dynamic-power (calculate-dynamic-voting-power member))
  )
    {
      reputation-score: (get reputation-score rep-data),
      activity-streak: (get activity-streak rep-data),
      total-contributions: (get total-contributions rep-data),
      dynamic-voting-power: dynamic-power,
      reputation-multiplier: (get reputation-multiplier rep-data)
    }
  )
)

(define-read-only (get-shared-resource (resource-id uint))
  (map-get? shared-resources resource-id)
)

(define-read-only (get-resource-loan (loan-id uint))
  (map-get? resource-loans loan-id)
)

(define-read-only (get-resource-review (resource-id uint) (reviewer principal))
  (map-get? resource-reviews {resource-id: resource-id, reviewer: reviewer})
)

(define-read-only (get-resource-sharing-settings)
  {
    next-resource-id: (var-get next-resource-id),
    sharing-fee-percentage: (var-get resource-sharing-fee)
  }
)

(define-read-only (calculate-resource-earnings (resource-id uint))
  (match (map-get? shared-resources resource-id)
    resource-data (let (
      (daily-rate (get daily-rate resource-data))
      (sharing-fee-rate (var-get resource-sharing-fee))
      (net-daily-rate (- daily-rate (/ (* daily-rate sharing-fee-rate) u100)))
    ) 
    (some {
      gross-daily-rate: daily-rate,
      net-daily-rate: net-daily-rate,
      sharing-fee-per-day: (/ (* daily-rate sharing-fee-rate) u100)
    }))
    none
  )
)

(define-read-only (check-resource-availability (resource-id uint))
  (match (map-get? shared-resources resource-id)
    resource-data {
      exists: true,
      available: (get available resource-data),
      owner: (get owner resource-data),
      daily-rate: (get daily-rate resource-data),
      deposit-required: (get deposit-required resource-data)
    }
    {
      exists: false,
      available: false,
      owner: 'SP000000000000000000002Q6VF78,
      daily-rate: u0,
      deposit-required: u0
    }
  )
)




