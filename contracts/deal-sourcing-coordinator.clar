;; Deal Sourcing Coordinator
;; Coordinate venture capital deal sourcing and startup evaluation,
;; track investment opportunities, manage deal pipeline, coordinate
;; due diligence, and optimize investment decisions

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_DEAL_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_ALREADY_VOTED (err u104))
(define-constant ERR_VOTING_CLOSED (err u105))
(define-constant ERR_INSUFFICIENT_FUNDS (err u106))

;; Data Variables
(define-data-var next-deal-id uint u1)
(define-data-var total-deals-processed uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points

;; Data Maps
(define-map deals
  { deal-id: uint }
  {
    startup-name: (string-ascii 100),
    founder: principal,
    investment-amount: uint,
    valuation: uint,
    created-at: uint,
    status: (string-ascii 20),
    due-diligence-score: uint,
    investor-count: uint,
    funds-raised: uint
  }
)

(define-map deal-investors
  { deal-id: uint, investor: principal }
  {
    investment-amount: uint,
    committed-at: uint,
    due-diligence-completed: bool
  }
)

(define-map investor-profiles
  { investor: principal }
  {
    name: (string-ascii 100),
    total-investments: uint,
    success-rate: uint,
    reputation-score: uint,
    active-deals: uint
  }
)

(define-map deal-votes
  { deal-id: uint, voter: principal }
  {
    vote: bool,
    voted-at: uint
  }
)

(define-map due-diligence-reports
  { deal-id: uint }
  {
    financial-score: uint,
    market-score: uint,
    team-score: uint,
    technology-score: uint,
    overall-score: uint,
    completed: bool,
    analyst: principal
  }
)

;; Read-only functions
(define-read-only (get-deal-info (deal-id uint))
  (map-get? deals { deal-id: deal-id })
)

(define-read-only (get-investor-profile (investor principal))
  (map-get? investor-profiles { investor: investor })
)

(define-read-only (get-due-diligence-report (deal-id uint))
  (map-get? due-diligence-reports { deal-id: deal-id })
)

(define-read-only (get-investor-commitment (deal-id uint) (investor principal))
  (map-get? deal-investors { deal-id: deal-id, investor: investor })
)

(define-read-only (get-total-deals)
  (var-get total-deals-processed)
)

(define-read-only (get-platform-stats)
  {
    total-deals: (var-get total-deals-processed),
    next-deal-id: (var-get next-deal-id),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

;; Public functions
(define-public (register-deal
    (startup-name (string-ascii 100))
    (investment-amount uint)
    (valuation uint)
  )
  (let
    (
      (deal-id (var-get next-deal-id))
      (current-block block-height)
    )
    (asserts! (> investment-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> valuation u0) ERR_INVALID_AMOUNT)
    
    ;; Create new deal record
    (map-set deals
      { deal-id: deal-id }
      {
        startup-name: startup-name,
        founder: tx-sender,
        investment-amount: investment-amount,
        valuation: valuation,
        created-at: current-block,
        status: "active",
        due-diligence-score: u0,
        investor-count: u0,
        funds-raised: u0
      }
    )
    
    ;; Update counters
    (var-set next-deal-id (+ deal-id u1))
    (var-set total-deals-processed (+ (var-get total-deals-processed) u1))
    
    (ok deal-id)
  )
)

(define-public (commit-investment (deal-id uint) (amount uint))
  (let
    (
      (deal-info (unwrap! (get-deal-info deal-id) ERR_DEAL_NOT_FOUND))
      (existing-commitment (get-investor-commitment deal-id tx-sender))
    )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-eq (get status deal-info) "active") ERR_VOTING_CLOSED)
    (asserts! (is-none existing-commitment) ERR_ALREADY_EXISTS)
    
    ;; Record investor commitment
    (map-set deal-investors
      { deal-id: deal-id, investor: tx-sender }
      {
        investment-amount: amount,
        committed-at: block-height,
        due-diligence-completed: false
      }
    )
    
    ;; Update deal statistics
    (map-set deals
      { deal-id: deal-id }
      (merge deal-info
        {
          investor-count: (+ (get investor-count deal-info) u1),
          funds-raised: (+ (get funds-raised deal-info) amount)
        }
      )
    )
    
    ;; Update investor profile
    (update-investor-profile tx-sender amount)
    
    (ok true)
  )
)

(define-public (complete-due-diligence
    (deal-id uint)
    (financial-score uint)
    (market-score uint)
    (team-score uint)
    (technology-score uint)
  )
  (let
    (
      (deal-info (unwrap! (get-deal-info deal-id) ERR_DEAL_NOT_FOUND))
      (overall-score (/ (+ financial-score market-score team-score technology-score) u4))
    )
    (asserts! (<= financial-score u100) ERR_INVALID_AMOUNT)
    (asserts! (<= market-score u100) ERR_INVALID_AMOUNT)
    (asserts! (<= team-score u100) ERR_INVALID_AMOUNT)
    (asserts! (<= technology-score u100) ERR_INVALID_AMOUNT)
    
    ;; Record due diligence report
    (map-set due-diligence-reports
      { deal-id: deal-id }
      {
        financial-score: financial-score,
        market-score: market-score,
        team-score: team-score,
        technology-score: technology-score,
        overall-score: overall-score,
        completed: true,
        analyst: tx-sender
      }
    )
    
    ;; Update deal with due diligence score
    (map-set deals
      { deal-id: deal-id }
      (merge deal-info
        {
          due-diligence-score: overall-score
        }
      )
    )
    
    ;; Mark due diligence as completed for investor
    (match (get-investor-commitment deal-id tx-sender)
      commitment
        (map-set deal-investors
          { deal-id: deal-id, investor: tx-sender }
          (merge commitment { due-diligence-completed: true })
        )
      true
    )
    
    (ok overall-score)
  )
)

(define-public (vote-on-deal (deal-id uint) (vote bool))
  (let
    (
      (deal-info (unwrap! (get-deal-info deal-id) ERR_DEAL_NOT_FOUND))
      (existing-vote (map-get? deal-votes { deal-id: deal-id, voter: tx-sender }))
    )
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (is-eq (get status deal-info) "active") ERR_VOTING_CLOSED)
    
    ;; Record vote
    (map-set deal-votes
      { deal-id: deal-id, voter: tx-sender }
      {
        vote: vote,
        voted-at: block-height
      }
    )
    
    (ok true)
  )
)

(define-public (close-deal (deal-id uint))
  (let
    (
      (deal-info (unwrap! (get-deal-info deal-id) ERR_DEAL_NOT_FOUND))
    )
    (asserts! (is-eq (get founder deal-info) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status deal-info) "active") ERR_VOTING_CLOSED)
    
    ;; Update deal status to closed
    (map-set deals
      { deal-id: deal-id }
      (merge deal-info { status: "closed" })
    )
    
    (ok true)
  )
)

;; Private functions
(define-private (update-investor-profile (investor principal) (amount uint))
  (let
    (
      (current-profile (default-to
        {
          name: "",
          total-investments: u0,
          success-rate: u0,
          reputation-score: u50,
          active-deals: u0
        }
        (get-investor-profile investor)
      ))
    )
    (map-set investor-profiles
      { investor: investor }
      (merge current-profile
        {
          total-investments: (+ (get total-investments current-profile) amount),
          active-deals: (+ (get active-deals current-profile) u1)
        }
      )
    )
  )
)


;; title: deal-sourcing-coordinator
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

