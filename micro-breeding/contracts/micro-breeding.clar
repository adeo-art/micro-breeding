;; MicroBreeding - Virtual Pet Genetics & Breeding Platform

;; ============================================================
;; SIP-009 NFT trait (informational - no impl-trait required)
;; The four public functions below satisfy the SIP-009 interface:
;;   get-last-token-id, get-token-uri, get-owner, transfer
;; ============================================================

;; ============================================================
;; Constants
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Breeding costs in uSTX (1 STX = 1,000,000 uSTX)
(define-constant BREED-FEE u5000000)

;; Platform cut on marketplace sales (5%)
(define-constant MARKET-FEE-BPS u500)
(define-constant BPS-DENOM u10000)

;; Max supply cap
(define-constant MAX-SUPPLY u1000000)

;; Error codes
(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-MAX-SUPPLY (err u102))
(define-constant ERR-SAME-PARENT (err u103))
(define-constant ERR-COOLDOWN (err u104))
(define-constant ERR-NOT-LISTED (err u105))
(define-constant ERR-BAD-PRICE (err u106))
(define-constant ERR-UNAUTHORIZED (err u107))
(define-constant ERR-TRANSFER-FAILED (err u108))
(define-constant ERR-INSUFFICIENT-FUNDS (err u109))

;; Breeding cooldown: ~144 blocks (~24 hours at 10 min/block)
(define-constant BREED-COOLDOWN u144)

;; ============================================================
;; Data structures
;; ============================================================

;; NFT definition
(define-non-fungible-token micro uint)

;; Counter for total minted
(define-data-var last-token-id uint u0)

;; Treasury balance (accumulated platform fees)
(define-data-var treasury uint u0)

;; Micro genetic data
;;   gene-dominant-a  : dominant gene slot A  (0-255)
;;   gene-dominant-b  : dominant gene slot B  (0-255)
;;   gene-recessive-a : recessive gene slot A (0-255)
;;   gene-recessive-b : recessive gene slot B (0-255)
;;   mutation-rate    : probability weight for mutation (0-100)
;;   generation       : breeding depth (0 = genesis)
;;   parent-a         : token-id of first parent  (0 = no parent)
;;   parent-b         : token-id of second parent (0 = no parent)
;;   lineage-hash     : opaque off-chain merkle commitment
;;   last-bred-block  : block height when last used for breeding
(define-map micro-genes
  { token-id: uint }
  {
    gene-dominant-a:  uint,
    gene-dominant-b:  uint,
    gene-recessive-a: uint,
    gene-recessive-b: uint,
    mutation-rate:    uint,
    generation:       uint,
    parent-a:         uint,
    parent-b:         uint,
    lineage-hash:     (buff 32),
    last-bred-block:  uint
  }
)

;; Marketplace listings: breeding rights
;;   seller    : principal who listed
;;   price     : price in uSTX
;;   active    : whether the listing is live
(define-map breed-listings
  { token-id: uint }
  {
    seller:  principal,
    price:   uint,
    active:  bool
  }
)

;; ============================================================
;; Read-only helpers
;; ============================================================

(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-token-uri (token-id uint))
  ;; URI is resolved off-chain via token-id; base URI managed by indexer
  (ok (some (concat "https://api.microbreeding.io/meta/" (uint-to-ascii token-id))))
)

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? micro token-id))
)

(define-read-only (get-genes (token-id uint))
  (map-get? micro-genes { token-id: token-id })
)

(define-read-only (get-listing (token-id uint))
  (map-get? breed-listings { token-id: token-id })
)

(define-read-only (get-treasury)
  (var-get treasury)
)

;; ============================================================
;; SIP-009 transfer
;; ============================================================

(define-public (transfer
    (token-id uint)
    (sender   principal)
    (receiver principal))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-OWNER)
    (nft-transfer? micro token-id sender receiver)
  )
)

;; ============================================================
;; Internal: pseudo-random seed
;;
;; Combines block vrf, block height, sender, and a nonce.
;; Not cryptographically secure; suitable for low-stakes gene rolls.
;; High-value randomness should be committed off-chain.
;; ============================================================

(define-private (pseudo-rand (nonce uint))
  (let (
    (vrf-seed (unwrap-panic (get-block-info? vrf-seed block-height)))
    (mix (sha256 (concat vrf-seed
                   (concat (unwrap-panic (to-consensus-buff? tx-sender))
                           (unwrap-panic (to-consensus-buff? nonce))))))
  )
    ;; Fold first 8 bytes into a uint
    (buff-to-uint mix)
  )
)

;; Convert a (buff 32) to uint by reading the first 8 bytes
(define-private (buff-to-uint (b (buff 32)))
  (+
    (* (buff-to-u8-at b u0) u72057594037927936)
    (* (buff-to-u8-at b u1) u281474976710656)
    (* (buff-to-u8-at b u2) u1099511627776)
    (* (buff-to-u8-at b u3) u4294967296)
    (* (buff-to-u8-at b u4) u16777216)
    (* (buff-to-u8-at b u5) u65536)
    (* (buff-to-u8-at b u6) u256)
    (buff-to-u8-at b u7)
  )
)

(define-private (buff-to-u8-at (b (buff 32)) (pos uint))
  (default-to u0 (index-of b (unwrap-panic (element-at b pos))))
)

;; ============================================================
;; Internal: inherit gene
;;
;; With probability (mutation-rate / 100) a fully random gene is
;; produced. Otherwise the gene is inherited from one of the
;; two parents chosen by the parity of the random seed.
;; ============================================================

(define-private (inherit-gene
    (parent-gene-a uint)
    (parent-gene-b uint)
    (mutation-rate uint)
    (rand-seed     uint))
  (let (
    (mut-check (mod rand-seed u100))
    (pick      (mod (/ rand-seed u100) u2))
    (mut-val   (mod (/ rand-seed u200) u256))
  )
    (if (< mut-check mutation-rate)
      ;; Mutation: new random value
      mut-val
      ;; Inheritance: pick from one parent
      (if (is-eq pick u0)
        parent-gene-a
        parent-gene-b
      )
    )
  )
)

;; ============================================================
;; Minting (owner-only genesis mints)
;; ============================================================

(define-public (mint-genesis
    (recipient     principal)
    (lineage-hash  (buff 32)))
  (let (
    (new-id   (+ (var-get last-token-id) u1))
    (r0 (pseudo-rand u0))
    (r1 (pseudo-rand u1))
    (r2 (pseudo-rand u2))
    (r3 (pseudo-rand u3))
    (r4 (pseudo-rand u4))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (< new-id MAX-SUPPLY) ERR-MAX-SUPPLY)
    (try! (nft-mint? micro new-id recipient))
    (map-set micro-genes { token-id: new-id }
      {
        gene-dominant-a:  (mod r0 u256),
        gene-dominant-b:  (mod r1 u256),
        gene-recessive-a: (mod r2 u256),
        gene-recessive-b: (mod r3 u256),
        mutation-rate:    (mod r4 u20),      ;; genesis mutation rate 0-19
        generation:       u0,
        parent-a:         u0,
        parent-b:         u0,
        lineage-hash:     lineage-hash,
        last-bred-block:  u0
      }
    )
    (var-set last-token-id new-id)
    (ok new-id)
  )
)

;; ============================================================
;; Breeding
;;
;; Caller must own both parents. A BREED-FEE is charged.
;; Both parents enter a cooldown period after breeding.
;; Dominant genes are inherited with priority; recessive genes
;; may surface randomly. The new Micros generation is max(a,b)+1.
;; ============================================================

(define-public (breed
    (parent-a-id   uint)
    (parent-b-id   uint)
    (lineage-hash  (buff 32)))
  (let (
    (caller      tx-sender)
    (owner-a     (unwrap! (nft-get-owner? micro parent-a-id) ERR-NOT-FOUND))
    (owner-b     (unwrap! (nft-get-owner? micro parent-b-id) ERR-NOT-FOUND))
    (genes-a     (unwrap! (map-get? micro-genes { token-id: parent-a-id }) ERR-NOT-FOUND))
    (genes-b     (unwrap! (map-get? micro-genes { token-id: parent-b-id }) ERR-NOT-FOUND))
    (new-id      (+ (var-get last-token-id) u1))
    (avg-mut-rate (/ (+ (get mutation-rate genes-a) (get mutation-rate genes-b)) u2))
    ;; Random seeds for each gene slot
    (r0 (pseudo-rand u10))
    (r1 (pseudo-rand u11))
    (r2 (pseudo-rand u12))
    (r3 (pseudo-rand u13))
    (r4 (pseudo-rand u14))
    (child-gen   (+ u1 (if (> (get generation genes-a) (get generation genes-b))
                         (get generation genes-a)
                         (get generation genes-b))))
  )
    ;; Validations
    (asserts! (is-eq caller owner-a) ERR-NOT-OWNER)
    (asserts! (is-eq caller owner-b) ERR-NOT-OWNER)
    (asserts! (not (is-eq parent-a-id parent-b-id)) ERR-SAME-PARENT)
    (asserts! (< new-id MAX-SUPPLY) ERR-MAX-SUPPLY)
    (asserts!
      (>= block-height (+ (get last-bred-block genes-a) BREED-COOLDOWN))
      ERR-COOLDOWN)
    (asserts!
      (>= block-height (+ (get last-bred-block genes-b) BREED-COOLDOWN))
      ERR-COOLDOWN)

    ;; Collect breeding fee
    (try! (stx-transfer? BREED-FEE caller (as-contract tx-sender)))
    (var-set treasury (+ (var-get treasury) BREED-FEE))

    ;; Mint offspring
    (try! (nft-mint? micro new-id caller))

    ;; Set offspring genes
    (map-set micro-genes { token-id: new-id }
      {
        gene-dominant-a:  (inherit-gene
                            (get gene-dominant-a genes-a)
                            (get gene-dominant-a genes-b)
                            avg-mut-rate r0),
        gene-dominant-b:  (inherit-gene
                            (get gene-dominant-b genes-a)
                            (get gene-dominant-b genes-b)
                            avg-mut-rate r1),
        gene-recessive-a: (inherit-gene
                            (get gene-recessive-a genes-a)
                            (get gene-recessive-a genes-b)
                            avg-mut-rate r2),
        gene-recessive-b: (inherit-gene
                            (get gene-recessive-b genes-a)
                            (get gene-recessive-b genes-b)
                            avg-mut-rate r3),
        mutation-rate:    (mod (+ avg-mut-rate (mod r4 u5)) u51),  ;; drift 0-50
        generation:       child-gen,
        parent-a:         parent-a-id,
        parent-b:         parent-b-id,
        lineage-hash:     lineage-hash,
        last-bred-block:  u0
      }
    )

    ;; Update parent cooldowns
    (map-set micro-genes { token-id: parent-a-id }
      (merge genes-a { last-bred-block: block-height })
    )
    (map-set micro-genes { token-id: parent-b-id }
      (merge genes-b { last-bred-block: block-height })
    )

    (var-set last-token-id new-id)
    (ok new-id)
  )
)

;; ============================================================
;; Breeding-rights marketplace
;; ============================================================

;; List a Micro's breeding rights for sale
(define-public (list-breeding-rights (token-id uint) (price uint))
  (let (
    (owner (unwrap! (nft-get-owner? micro token-id) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender owner) ERR-NOT-OWNER)
    (asserts! (> price u0) ERR-BAD-PRICE)
    (map-set breed-listings { token-id: token-id }
      { seller: tx-sender, price: price, active: true }
    )
    (ok true)
  )
)

;; Cancel a breeding-rights listing
(define-public (cancel-listing (token-id uint))
  (let (
    (listing (unwrap! (map-get? breed-listings { token-id: token-id }) ERR-NOT-LISTED))
  )
    (asserts! (is-eq tx-sender (get seller listing)) ERR-NOT-OWNER)
    (map-set breed-listings { token-id: token-id }
      (merge listing { active: false })
    )
    (ok true)
  )
)

;; Purchase breeding rights: buyer pays, contract splits fee/seller proceeds,
;; and immediately triggers a breed with the buyer's chosen second parent.
(define-public (purchase-and-breed
    (listed-id     uint)
    (buyer-parent  uint)
    (lineage-hash  (buff 32)))
  (let (
    (caller  tx-sender)
    (listing (unwrap! (map-get? breed-listings { token-id: listed-id }) ERR-NOT-LISTED))
    (seller  (get seller listing))
    (price   (get price  listing))
    (fee     (/ (* price MARKET-FEE-BPS) BPS-DENOM))
    (payout  (- price fee))
    (buyer-owner (unwrap! (nft-get-owner? micro buyer-parent) ERR-NOT-FOUND))
  )
    (asserts! (get active listing) ERR-NOT-LISTED)
    (asserts! (is-eq caller buyer-owner) ERR-NOT-OWNER)

    ;; Collect listing price from buyer
    (try! (stx-transfer? price caller (as-contract tx-sender)))

    ;; Pay seller
    (try! (as-contract (stx-transfer? payout tx-sender seller)))

    ;; Accrue platform fee
    (var-set treasury (+ (var-get treasury) fee))

    ;; Deactivate listing
    (map-set breed-listings { token-id: listed-id }
      (merge listing { active: false })
    )

    ;; The listed Micro is temporarily "loaned" as parent-a.
    ;; The owner of the listed Micro is the seller; to allow breeding
    ;; we verify seller still owns it, then breed on their behalf.
    (let (
      (listed-owner (unwrap! (nft-get-owner? micro listed-id) ERR-NOT-FOUND))
    )
      (asserts! (is-eq seller listed-owner) ERR-NOT-OWNER)

      ;; Inline breed logic (mirrors breed but waives second ownership check)
      (let (
        (genes-a     (unwrap! (map-get? micro-genes { token-id: listed-id }) ERR-NOT-FOUND))
        (genes-b     (unwrap! (map-get? micro-genes { token-id: buyer-parent }) ERR-NOT-FOUND))
        (new-id      (+ (var-get last-token-id) u1))
        (avg-mut-rate (/ (+ (get mutation-rate genes-a) (get mutation-rate genes-b)) u2))
        (r0 (pseudo-rand u20))
        (r1 (pseudo-rand u21))
        (r2 (pseudo-rand u22))
        (r3 (pseudo-rand u23))
        (r4 (pseudo-rand u24))
        (child-gen   (+ u1 (if (> (get generation genes-a) (get generation genes-b))
                             (get generation genes-a)
                             (get generation genes-b))))
      )
        (asserts! (not (is-eq listed-id buyer-parent)) ERR-SAME-PARENT)
        (asserts! (< new-id MAX-SUPPLY) ERR-MAX-SUPPLY)
        (asserts!
          (>= block-height (+ (get last-bred-block genes-a) BREED-COOLDOWN))
          ERR-COOLDOWN)
        (asserts!
          (>= block-height (+ (get last-bred-block genes-b) BREED-COOLDOWN))
          ERR-COOLDOWN)

        ;; Breed fee already covered by listing price; no additional fee here
        (try! (nft-mint? micro new-id caller))

        (map-set micro-genes { token-id: new-id }
          {
            gene-dominant-a:  (inherit-gene
                                (get gene-dominant-a genes-a)
                                (get gene-dominant-a genes-b)
                                avg-mut-rate r0),
            gene-dominant-b:  (inherit-gene
                                (get gene-dominant-b genes-a)
                                (get gene-dominant-b genes-b)
                                avg-mut-rate r1),
            gene-recessive-a: (inherit-gene
                                (get gene-recessive-a genes-a)
                                (get gene-recessive-a genes-b)
                                avg-mut-rate r2),
            gene-recessive-b: (inherit-gene
                                (get gene-recessive-b genes-a)
                                (get gene-recessive-b genes-b)
                                avg-mut-rate r3),
            mutation-rate:    (mod (+ avg-mut-rate (mod r4 u5)) u51),
            generation:       child-gen,
            parent-a:         listed-id,
            parent-b:         buyer-parent,
            lineage-hash:     lineage-hash,
            last-bred-block:  u0
          }
        )

        ;; Update parent cooldowns
        (map-set micro-genes { token-id: listed-id }
          (merge genes-a { last-bred-block: block-height })
        )
        (map-set micro-genes { token-id: buyer-parent }
          (merge genes-b { last-bred-block: block-height })
        )

        (var-set last-token-id new-id)
        (ok new-id)
      )
    )
  )
)

;; ============================================================
;; Treasury withdrawal (owner only)
;; ============================================================

(define-public (withdraw-treasury (amount uint))
  (let (
    (bal (var-get treasury))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (<= amount bal) ERR-INSUFFICIENT-FUNDS)
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
    (var-set treasury (- bal amount))
    (ok amount)
  )
)

;; ============================================================
;; Helpers (ASCII conversion for token-uri)
;; ============================================================

(define-private (uint-to-ascii (n uint))
  ;; Returns a simple decimal string representation for small uint values.
  ;; Supports up to 7 digits (covers MAX-SUPPLY of 1,000,000).
  (let (
    (d6 (/ n u1000000))
    (d5 (/ (mod n u1000000) u100000))
    (d4 (/ (mod n u100000)  u10000))
    (d3 (/ (mod n u10000)   u1000))
    (d2 (/ (mod n u1000)    u100))
    (d1 (/ (mod n u100)     u10))
    (d0 (mod n u10))
  )
    (concat
      (if (> d6 u0) (digit-to-ascii d6) "")
      (concat
        (if (or (> d6 u0) (> d5 u0)) (digit-to-ascii d5) "")
        (concat
          (if (or (> d6 u0) (> d5 u0) (> d4 u0)) (digit-to-ascii d4) "")
          (concat
            (if (or (> d6 u0) (> d5 u0) (> d4 u0) (> d3 u0)) (digit-to-ascii d3) "")
            (concat
              (if (or (> d6 u0) (> d5 u0) (> d4 u0) (> d3 u0) (> d2 u0)) (digit-to-ascii d2) "")
              (concat
                (if (or (> d6 u0) (> d5 u0) (> d4 u0) (> d3 u0) (> d2 u0) (> d1 u0)) (digit-to-ascii d1) "")
                (digit-to-ascii d0)
              )
            )
          )
        )
      )
    )
  )
)

(define-private (digit-to-ascii (d uint))
  (if (is-eq d u0) "0"
  (if (is-eq d u1) "1"
  (if (is-eq d u2) "2"
  (if (is-eq d u3) "3"
  (if (is-eq d u4) "4"
  (if (is-eq d u5) "5"
  (if (is-eq d u6) "6"
  (if (is-eq d u7) "7"
  (if (is-eq d u8) "8"
  "9")))))))))
)
