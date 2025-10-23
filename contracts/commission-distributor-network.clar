;; Commission Distributor Network - Affiliate Marketing Platform
;; Tracks clicks, conversions, and distributes commissions automatically

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-invalid-status (err u106))
(define-constant err-campaign-inactive (err u107))
(define-constant err-conversion-verified (err u108))

;; Data Variables
(define-data-var campaign-nonce uint u0)
(define-data-var click-nonce uint u0)
(define-data-var conversion-nonce uint u0)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; Data Maps

;; Brand/Merchant registration
(define-map brands
  principal
  {
    name: (string-ascii 100),
    active: bool,
    total-campaigns: uint,
    total-spent: uint,
    registered-at: uint
  }
)

;; Affiliate registration
(define-map affiliates
  principal
  {
    name: (string-ascii 100),
    active: bool,
    total-clicks: uint,
    total-conversions: uint,
    total-earned: uint,
    joined-at: uint
  }
)

;; Campaign configuration
(define-map campaigns
  uint
  {
    brand: principal,
    name: (string-ascii 100),
    commission-rate: uint, ;; Percentage (e.g., 10 = 10%)
    budget: uint,
    spent: uint,
    active: bool,
    total-clicks: uint,
    total-conversions: uint,
    created-at: uint
  }
)

;; Click tracking
(define-map clicks
  uint
  {
    campaign-id: uint,
    affiliate: principal,
    click-timestamp: uint,
    converted: bool,
    conversion-id: uint
  }
)

;; Conversion tracking
(define-map conversions
  uint
  {
    click-id: uint,
    campaign-id: uint,
    affiliate: principal,
    sale-amount: uint,
    commission-amount: uint,
    verified: bool,
    paid: bool,
    timestamp: uint
  }
)

;; Brand campaign budget tracking
(define-map campaign-budgets
  uint
  uint  ;; Available balance
)

;; Read-Only Functions

(define-read-only (get-brand (brand-address principal))
  (map-get? brands brand-address)
)

(define-read-only (get-affiliate (affiliate-address principal))
  (map-get? affiliates affiliate-address)
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns campaign-id)
)

(define-read-only (get-click (click-id uint))
  (map-get? clicks click-id)
)

(define-read-only (get-conversion (conversion-id uint))
  (map-get? conversions conversion-id)
)

(define-read-only (get-campaign-budget (campaign-id uint))
  (default-to u0 (map-get? campaign-budgets campaign-id))
)

(define-read-only (get-platform-fee-percentage)
  (ok (var-get platform-fee-percentage))
)

(define-read-only (get-campaign-stats (campaign-id uint))
  (let
    (
      (campaign-data (unwrap! (map-get? campaigns campaign-id) err-not-found))
    )
    (ok {
      clicks: (get total-clicks campaign-data),
      conversions: (get total-conversions campaign-data),
      spent: (get spent campaign-data),
      budget: (get budget campaign-data),
      active: (get active campaign-data)
    })
  )
)

(define-read-only (get-affiliate-stats (affiliate-address principal))
  (let
    (
      (affiliate-data (unwrap! (map-get? affiliates affiliate-address) err-not-found))
    )
    (ok {
      clicks: (get total-clicks affiliate-data),
      conversions: (get total-conversions affiliate-data),
      earned: (get total-earned affiliate-data),
      active: (get active affiliate-data)
    })
  )
)

;; Public Functions

;; Register as a brand/merchant
(define-public (register-brand (name (string-ascii 100)))
  (let
    (
      (existing-brand (map-get? brands tx-sender))
    )
    (asserts! (is-none existing-brand) err-already-exists)
    (ok (map-set brands tx-sender {
      name: name,
      active: true,
      total-campaigns: u0,
      total-spent: u0,
      registered-at: stacks-block-height
    }))
  )
)

;; Register as an affiliate
(define-public (register-affiliate (name (string-ascii 100)))
  (let
    (
      (existing-affiliate (map-get? affiliates tx-sender))
    )
    (asserts! (is-none existing-affiliate) err-already-exists)
    (ok (map-set affiliates tx-sender {
      name: name,
      active: true,
      total-clicks: u0,
      total-conversions: u0,
      total-earned: u0,
      joined-at: stacks-block-height
    }))
  )
)

;; Create a new campaign (by brand)
(define-public (create-campaign (name (string-ascii 100)) (commission-rate uint) (initial-budget uint))
  (let
    (
      (campaign-id (+ (var-get campaign-nonce) u1))
      (brand-data (unwrap! (map-get? brands tx-sender) err-unauthorized))
    )
    (asserts! (get active brand-data) err-unauthorized)
    (asserts! (> commission-rate u0) err-invalid-amount)
    (asserts! (<= commission-rate u100) err-invalid-amount)
    (asserts! (> initial-budget u0) err-invalid-amount)
    
    (map-set campaigns campaign-id {
      brand: tx-sender,
      name: name,
      commission-rate: commission-rate,
      budget: initial-budget,
      spent: u0,
      active: true,
      total-clicks: u0,
      total-conversions: u0,
      created-at: stacks-block-height
    })
    
    (map-set campaign-budgets campaign-id initial-budget)
    
    (map-set brands tx-sender (merge brand-data {
      total-campaigns: (+ (get total-campaigns brand-data) u1)
    }))
    
    (var-set campaign-nonce campaign-id)
    (ok campaign-id)
  )
)

;; Track a click (by affiliate)
(define-public (track-click (campaign-id uint))
  (let
    (
      (click-id (+ (var-get click-nonce) u1))
      (campaign-data (unwrap! (map-get? campaigns campaign-id) err-not-found))
      (affiliate-data (unwrap! (map-get? affiliates tx-sender) err-unauthorized))
    )
    (asserts! (get active affiliate-data) err-unauthorized)
    (asserts! (get active campaign-data) err-campaign-inactive)
    
    (map-set clicks click-id {
      campaign-id: campaign-id,
      affiliate: tx-sender,
      click-timestamp: stacks-block-height,
      converted: false,
      conversion-id: u0
    })
    
    (map-set campaigns campaign-id (merge campaign-data {
      total-clicks: (+ (get total-clicks campaign-data) u1)
    }))
    
    (map-set affiliates tx-sender (merge affiliate-data {
      total-clicks: (+ (get total-clicks affiliate-data) u1)
    }))
    
    (var-set click-nonce click-id)
    (ok click-id)
  )
)

;; Record and verify a conversion (by brand)
(define-public (verify-conversion (click-id uint) (sale-amount uint))
  (let
    (
      (conversion-id (+ (var-get conversion-nonce) u1))
      (click-data (unwrap! (map-get? clicks click-id) err-not-found))
      (campaign-data (unwrap! (map-get? campaigns (get campaign-id click-data)) err-not-found))
      (affiliate-data (unwrap! (map-get? affiliates (get affiliate click-data)) err-not-found))
      (commission-amount (/ (* sale-amount (get commission-rate campaign-data)) u100))
      (platform-fee (/ (* commission-amount (var-get platform-fee-percentage)) u100))
      (net-commission (- commission-amount platform-fee))
      (available-budget (get-campaign-budget (get campaign-id click-data)))
    )
    (asserts! (is-eq tx-sender (get brand campaign-data)) err-unauthorized)
    (asserts! (not (get converted click-data)) err-conversion-verified)
    (asserts! (> sale-amount u0) err-invalid-amount)
    (asserts! (>= available-budget commission-amount) err-insufficient-balance)
    
    ;; Record conversion
    (map-set conversions conversion-id {
      click-id: click-id,
      campaign-id: (get campaign-id click-data),
      affiliate: (get affiliate click-data),
      sale-amount: sale-amount,
      commission-amount: net-commission,
      verified: true,
      paid: false,
      timestamp: stacks-block-height
    })
    
    ;; Update click as converted
    (map-set clicks click-id (merge click-data {
      converted: true,
      conversion-id: conversion-id
    }))
    
    ;; Update campaign stats
    (map-set campaigns (get campaign-id click-data) (merge campaign-data {
      total-conversions: (+ (get total-conversions campaign-data) u1),
      spent: (+ (get spent campaign-data) commission-amount)
    }))
    
    ;; Update campaign budget
    (map-set campaign-budgets (get campaign-id click-data) (- available-budget commission-amount))
    
    ;; Update affiliate stats
    (map-set affiliates (get affiliate click-data) (merge affiliate-data {
      total-conversions: (+ (get total-conversions affiliate-data) u1),
      total-earned: (+ (get total-earned affiliate-data) net-commission)
    }))
    
    ;; Update brand stats
    (let
      (
        (brand-data (unwrap! (map-get? brands (get brand campaign-data)) err-not-found))
      )
      (map-set brands (get brand campaign-data) (merge brand-data {
        total-spent: (+ (get total-spent brand-data) commission-amount)
      }))
    )
    
    (var-set conversion-nonce conversion-id)
    (ok conversion-id)
  )
)

;; Add budget to campaign (by brand)
(define-public (add-campaign-budget (campaign-id uint) (amount uint))
  (let
    (
      (campaign-data (unwrap! (map-get? campaigns campaign-id) err-not-found))
      (current-budget (get-campaign-budget campaign-id))
    )
    (asserts! (is-eq tx-sender (get brand campaign-data)) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set campaign-budgets campaign-id (+ current-budget amount))
    (map-set campaigns campaign-id (merge campaign-data {
      budget: (+ (get budget campaign-data) amount)
    }))
    
    (ok true)
  )
)

;; Toggle campaign active status (by brand)
(define-public (toggle-campaign-status (campaign-id uint))
  (let
    (
      (campaign-data (unwrap! (map-get? campaigns campaign-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get brand campaign-data)) err-unauthorized)
    
    (ok (map-set campaigns campaign-id (merge campaign-data {
      active: (not (get active campaign-data))
    })))
  )
)

;; Toggle affiliate active status (by affiliate)
(define-public (toggle-affiliate-status)
  (let
    (
      (affiliate-data (unwrap! (map-get? affiliates tx-sender) err-not-found))
    )
    (ok (map-set affiliates tx-sender (merge affiliate-data {
      active: (not (get active affiliate-data))
    })))
  )
)

;; Admin function to update platform fee (owner only)
(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-amount) ;; Max 20% platform fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)
