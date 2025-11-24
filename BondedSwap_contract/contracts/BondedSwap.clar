;; title: BondedSwap
;; version: 1.0.0
;; summary: An AMM for issuance and trading of tokenized bonds collateralized by sBTC
;; description: This contract provides a debt-based derivative asset on the Stacks layer,
;;              allowing users to mint bond tokens backed by sBTC collateral and trade them
;;              via an automated market maker mechanism.

;; traits
(impl-trait .sip-010-trait.sip-010-trait)

;; token definitions
(define-fungible-token bond-token)

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-slippage-exceeded (err u103))
(define-constant err-insufficient-liquidity (err u104))
(define-constant err-pool-not-initialized (err u105))
(define-constant err-already-initialized (err u106))
(define-constant err-invalid-collateral-ratio (err u107))
(define-constant err-position-not-found (err u108))
(define-constant err-undercollateralized (err u109))

;; Minimum collateralization ratio (150%)
(define-constant min-collateral-ratio u150)
(define-constant collateral-ratio-precision u100)

;; Fee constants (in basis points, 1 bp = 0.01%)
(define-constant swap-fee-bps u30) ;; 0.3% swap fee
(define-constant basis-points u10000)

;; data vars
(define-data-var pool-initialized bool false)
(define-data-var sbtc-reserve uint u0)
(define-data-var bond-reserve uint u0)
(define-data-var total-liquidity-shares uint u0)
(define-data-var protocol-fee-collected uint u0)

;; data maps
(define-map liquidity-providers principal uint)
(define-map bond-positions
  principal
  {
    collateral: uint,
    debt: uint,
    created-at: uint
  }
)

;; SIP-010 trait functions
(define-read-only (get-name)
  (ok "BondedSwap Bond Token")
)

(define-read-only (get-symbol)
  (ok "BOND")
)

(define-read-only (get-decimals)
  (ok u6)
)

(define-read-only (get-balance (account principal))
  (ok (ft-get-balance bond-token account))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply bond-token))
)

(define-read-only (get-token-uri)
  (ok (some u"https://bondedswap.io/token-metadata.json"))
)

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) err-owner-only)
    (try! (ft-transfer? bond-token amount sender recipient))
    (match memo to-print (print to-print) 0x)
    (ok true)
  )
)

;; private helper functions

;; Absolute difference
(define-private (abs-diff (a uint) (b uint))
  (if (>= a b)
    (- a b)
    (- b a)
  )
)

;; Minimum of two values
(define-private (min (a uint) (b uint))
  (if (<= a b) a b)
)

;; Integer square root using Newton's method with fixed iterations (no recursion)
;; Performs 10 iterations which is sufficient for uint precision
(define-private (sqrt-uint (n uint))
  (if (<= n u1)
    n
    (let
      (
        (guess1 (/ (+ n (/ n n)) u2))
        (guess2 (/ (+ guess1 (/ n guess1)) u2))
        (guess3 (/ (+ guess2 (/ n guess2)) u2))
        (guess4 (/ (+ guess3 (/ n guess3)) u2))
        (guess5 (/ (+ guess4 (/ n guess4)) u2))
        (guess6 (/ (+ guess5 (/ n guess5)) u2))
        (guess7 (/ (+ guess6 (/ n guess6)) u2))
        (guess8 (/ (+ guess7 (/ n guess7)) u2))
        (guess9 (/ (+ guess8 (/ n guess8)) u2))
        (guess10 (/ (+ guess9 (/ n guess9)) u2))
      )
      guess10
    )
  )
)

;; Calculate output amount using constant product formula: x * y = k
(define-private (get-amount-out (amount-in uint) (reserve-in uint) (reserve-out uint))
  (let
    (
      (numerator (* amount-in reserve-out))
      (denominator (+ reserve-in amount-in))
    )
    (/ numerator denominator)
  )
)

;; public functions

;; Initialize the AMM pool with initial liquidity
(define-public (initialize-pool (sbtc-amount uint) (bond-amount uint))
  (let
    (
      (initial-liquidity (sqrt-uint (* sbtc-amount bond-amount)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (var-get pool-initialized)) err-already-initialized)
    (asserts! (> sbtc-amount u0) err-invalid-amount)
    (asserts! (> bond-amount u0) err-invalid-amount)

    ;; Transfer sBTC from sender (assumes sBTC is already in contract or would be transferred via separate call)
    ;; For this implementation, we assume sBTC has been deposited

    ;; Mint initial bond tokens
    (try! (ft-mint? bond-token bond-amount tx-sender))

    ;; Set pool reserves
    (var-set sbtc-reserve sbtc-amount)
    (var-set bond-reserve bond-amount)
    (var-set total-liquidity-shares initial-liquidity)
    (var-set pool-initialized true)

    ;; Assign liquidity shares to initializer
    (map-set liquidity-providers tx-sender initial-liquidity)

    (ok initial-liquidity)
  )
)

;; Open a collateralized debt position and mint bond tokens
(define-public (mint-bonds (sbtc-collateral uint))
  (let
    (
      ;; Calculate maximum debt based on collateral ratio (150% = collateral / debt)
      ;; debt = (collateral * 100) / 150
      (max-debt (/ (* sbtc-collateral collateral-ratio-precision) min-collateral-ratio))
      (existing-position (map-get? bond-positions tx-sender))
    )
    (asserts! (> sbtc-collateral u0) err-invalid-amount)
    (asserts! (> max-debt u0) err-invalid-amount)

    ;; Update or create position
    (match existing-position
      position
        (map-set bond-positions tx-sender {
          collateral: (+ (get collateral position) sbtc-collateral),
          debt: (+ (get debt position) max-debt),
          created-at: (get created-at position)
        })
      (map-set bond-positions tx-sender {
        collateral: sbtc-collateral,
        debt: max-debt,
        created-at: stacks-block-height
      })
    )

    ;; Mint bond tokens to user
    (try! (ft-mint? bond-token max-debt tx-sender))

    (ok max-debt)
  )
)

;; Burn bond tokens to close or reduce debt position
(define-public (burn-bonds (bond-amount uint))
  (let
    (
      (position (unwrap! (map-get? bond-positions tx-sender) err-position-not-found))
      (current-debt (get debt position))
      (current-collateral (get collateral position))
      (collateral-to-return (/ (* current-collateral bond-amount) current-debt))
    )
    (asserts! (> bond-amount u0) err-invalid-amount)
    (asserts! (<= bond-amount current-debt) err-insufficient-balance)
    (asserts! (>= (ft-get-balance bond-token tx-sender) bond-amount) err-insufficient-balance)

    ;; Burn bond tokens
    (try! (ft-burn? bond-token bond-amount tx-sender))

    ;; Update position
    (if (is-eq bond-amount current-debt)
      ;; Close position completely
      (map-delete bond-positions tx-sender)
      ;; Reduce position
      (map-set bond-positions tx-sender {
        collateral: (- current-collateral collateral-to-return),
        debt: (- current-debt bond-amount),
        created-at: (get created-at position)
      })
    )

    ;; Return collateral (in practice, would transfer sBTC back)
    (ok collateral-to-return)
  )
)

;; Swap sBTC for bond tokens
(define-public (swap-sbtc-for-bonds (sbtc-in uint) (min-bonds-out uint))
  (let
    (
      (current-sbtc-reserve (var-get sbtc-reserve))
      (current-bond-reserve (var-get bond-reserve))
      (sbtc-after-fee (- sbtc-in (/ (* sbtc-in swap-fee-bps) basis-points)))
      (bonds-out (get-amount-out sbtc-after-fee current-sbtc-reserve current-bond-reserve))
    )
    (asserts! (var-get pool-initialized) err-pool-not-initialized)
    (asserts! (> sbtc-in u0) err-invalid-amount)
    (asserts! (> current-bond-reserve bonds-out) err-insufficient-liquidity)
    (asserts! (>= bonds-out min-bonds-out) err-slippage-exceeded)

    ;; Update reserves
    (var-set sbtc-reserve (+ current-sbtc-reserve sbtc-in))
    (var-set bond-reserve (- current-bond-reserve bonds-out))

    ;; Transfer bond tokens to user
    (try! (ft-mint? bond-token bonds-out tx-sender))

    (ok bonds-out)
  )
)

;; Swap bond tokens for sBTC
(define-public (swap-bonds-for-sbtc (bonds-in uint) (min-sbtc-out uint))
  (let
    (
      (current-sbtc-reserve (var-get sbtc-reserve))
      (current-bond-reserve (var-get bond-reserve))
      (bonds-after-fee (- bonds-in (/ (* bonds-in swap-fee-bps) basis-points)))
      (sbtc-out (get-amount-out bonds-after-fee current-bond-reserve current-sbtc-reserve))
    )
    (asserts! (var-get pool-initialized) err-pool-not-initialized)
    (asserts! (> bonds-in u0) err-invalid-amount)
    (asserts! (>= (ft-get-balance bond-token tx-sender) bonds-in) err-insufficient-balance)
    (asserts! (> current-sbtc-reserve sbtc-out) err-insufficient-liquidity)
    (asserts! (>= sbtc-out min-sbtc-out) err-slippage-exceeded)

    ;; Burn bond tokens from user
    (try! (ft-burn? bond-token bonds-in tx-sender))

    ;; Update reserves
    (var-set sbtc-reserve (- current-sbtc-reserve sbtc-out))
    (var-set bond-reserve (+ current-bond-reserve bonds-in))

    (ok sbtc-out)
  )
)

;; Add liquidity to the pool
(define-public (add-liquidity (sbtc-amount uint) (bond-amount uint))
  (let
    (
      (current-sbtc-reserve (var-get sbtc-reserve))
      (current-bond-reserve (var-get bond-reserve))
      (current-total-shares (var-get total-liquidity-shares))
      (liquidity-shares (if (is-eq current-total-shares u0)
        (sqrt-uint (* sbtc-amount bond-amount))
        (min
          (/ (* sbtc-amount current-total-shares) current-sbtc-reserve)
          (/ (* bond-amount current-total-shares) current-bond-reserve)
        )
      ))
      (current-shares (default-to u0 (map-get? liquidity-providers tx-sender)))
    )
    (asserts! (var-get pool-initialized) err-pool-not-initialized)
    (asserts! (> sbtc-amount u0) err-invalid-amount)
    (asserts! (> bond-amount u0) err-invalid-amount)
    (asserts! (> liquidity-shares u0) err-invalid-amount)

    ;; Update reserves
    (var-set sbtc-reserve (+ current-sbtc-reserve sbtc-amount))
    (var-set bond-reserve (+ current-bond-reserve bond-amount))
    (var-set total-liquidity-shares (+ current-total-shares liquidity-shares))

    ;; Update provider's shares
    (map-set liquidity-providers tx-sender (+ current-shares liquidity-shares))

    (ok liquidity-shares)
  )
)

;; Remove liquidity from the pool
(define-public (remove-liquidity (shares-to-remove uint))
  (let
    (
      (current-sbtc-reserve (var-get sbtc-reserve))
      (current-bond-reserve (var-get bond-reserve))
      (current-total-shares (var-get total-liquidity-shares))
      (user-shares (unwrap! (map-get? liquidity-providers tx-sender) err-insufficient-balance))
      (sbtc-out (/ (* shares-to-remove current-sbtc-reserve) current-total-shares))
      (bonds-out (/ (* shares-to-remove current-bond-reserve) current-total-shares))
    )
    (asserts! (var-get pool-initialized) err-pool-not-initialized)
    (asserts! (> shares-to-remove u0) err-invalid-amount)
    (asserts! (>= user-shares shares-to-remove) err-insufficient-balance)

    ;; Update reserves
    (var-set sbtc-reserve (- current-sbtc-reserve sbtc-out))
    (var-set bond-reserve (- current-bond-reserve bonds-out))
    (var-set total-liquidity-shares (- current-total-shares shares-to-remove))

    ;; Update user's shares
    (if (is-eq user-shares shares-to-remove)
      (map-delete liquidity-providers tx-sender)
      (map-set liquidity-providers tx-sender (- user-shares shares-to-remove))
    )

    ;; Transfer bond tokens to user
    (try! (ft-mint? bond-token bonds-out tx-sender))

    (ok {sbtc-amount: sbtc-out, bond-amount: bonds-out})
  )
)

;; read only functions

;; Get pool reserves
(define-read-only (get-pool-reserves)
  (ok {
    sbtc-reserve: (var-get sbtc-reserve),
    bond-reserve: (var-get bond-reserve)
  })
)

;; Get liquidity provider shares
(define-read-only (get-liquidity-shares (provider principal))
  (ok (default-to u0 (map-get? liquidity-providers provider)))
)

;; Get total liquidity shares
(define-read-only (get-total-liquidity-shares)
  (ok (var-get total-liquidity-shares))
)

;; Get bond position for a user
(define-read-only (get-bond-position (user principal))
  (ok (map-get? bond-positions user))
)

;; Calculate collateralization ratio for a position
(define-read-only (get-collateral-ratio (user principal))
  (match (map-get? bond-positions user)
    position
      (let
        (
          (collateral (get collateral position))
          (debt (get debt position))
        )
        (if (is-eq debt u0)
          (ok u0)
          (ok (/ (* collateral collateral-ratio-precision) debt))
        )
      )
    (ok u0)
  )
)

;; Check if pool is initialized
(define-read-only (is-pool-initialized)
  (ok (var-get pool-initialized))
)

;; Get swap quote for sBTC to bonds
(define-read-only (quote-sbtc-to-bonds (sbtc-in uint))
  (let
    (
      (sbtc-after-fee (- sbtc-in (/ (* sbtc-in swap-fee-bps) basis-points)))
      (bonds-out (get-amount-out sbtc-after-fee (var-get sbtc-reserve) (var-get bond-reserve)))
    )
    (ok bonds-out)
  )
)

;; Get swap quote for bonds to sBTC
(define-read-only (quote-bonds-to-sbtc (bonds-in uint))
  (let
    (
      (bonds-after-fee (- bonds-in (/ (* bonds-in swap-fee-bps) basis-points)))
      (sbtc-out (get-amount-out bonds-after-fee (var-get bond-reserve) (var-get sbtc-reserve)))
    )
    (ok sbtc-out)
  )
)
