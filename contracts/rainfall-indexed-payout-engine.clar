;; Rainfall Indexed Payout Engine
;; Parametric weather insurance with automatic payouts based on rainfall thresholds

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-POLICY-NOT-FOUND (err u101))
(define-constant ERR-INVALID-THRESHOLD (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-POLICY-EXPIRED (err u104))
(define-constant ERR-ALREADY-PAID (err u105))
(define-constant ERR-THRESHOLD-NOT-MET (err u106))
(define-constant ERR-ORACLE-NOT-VERIFIED (err u107))

;; Policy Types
(define-constant POLICY-DROUGHT u1)
(define-constant POLICY-FLOOD u2)
(define-constant POLICY-FROST u3)

;; Payout Status
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-TRIGGERED u2)
(define-constant STATUS-PAID u3)
(define-constant STATUS-EXPIRED u4)

;; Data Variables
(define-data-var policy-nonce uint u0)
(define-data-var reading-nonce uint u0)
(define-data-var total-policies uint u0)
(define-data-var total-payouts uint u0)
(define-data-var total-premiums uint u0)

;; Data Maps
(define-map weather-policies
    uint
    {
        farmer: principal,
        insurer: principal,
        policy-type: uint,
        coverage-amount: uint,
        premium-paid: uint,
        start-block: uint,
        end-block: uint,
        rainfall-threshold-min: uint,
        rainfall-threshold-max: uint,
        location-lat: int,
        location-lon: int,
        status: uint,
        payout-triggered: bool,
        payout-amount: uint
    }
)

(define-map weather-readings
    uint
    {
        policy-id: uint,
        reading-block: uint,
        rainfall-amount: uint,
        temperature: int,
        oracle: principal,
        verified: bool,
        reading-hash: (buff 32)
    }
)

(define-map farmer-policies
    principal
    (list 50 uint)
)

(define-map policy-readings
    uint
    (list 200 uint)
)

(define-map verified-oracles
    principal
    {
        name: (string-ascii 100),
        is-active: bool,
        verification-block: uint,
        total-readings: uint
    }
)

(define-map payout-history
    {policy-id: uint, payout-number: uint}
    {
        amount: uint,
        triggered-block: uint,
        paid-block: uint,
        rainfall-reading: uint
    }
)

;; Private Functions
(define-private (is-policy-owner (policy-id uint) (user principal))
    (match (map-get? weather-policies policy-id)
        policy (is-eq (get farmer policy) user)
        false
    )
)

(define-private (is-policy-active (policy-id uint))
    (match (map-get? weather-policies policy-id)
        policy (and
            (is-eq (get status policy) STATUS-ACTIVE)
            (>= stacks-block-height (get start-block policy))
            (< stacks-block-height (get end-block policy))
        )
        false
    )
)

(define-private (check-threshold-breach (policy-type uint) (rainfall uint) (min-threshold uint) (max-threshold uint))
    (if (is-eq policy-type POLICY-DROUGHT)
        (< rainfall min-threshold)
        (if (is-eq policy-type POLICY-FLOOD)
            (> rainfall max-threshold)
            false
        )
    )
)

(define-private (calculate-payout (coverage uint) (threshold uint) (actual uint) (policy-type uint))
    (let
        ((deviation (if (is-eq policy-type POLICY-DROUGHT)
            (if (< actual threshold) (- threshold actual) u0)
            (if (> actual threshold) (- actual threshold) u0)
        )))
        (if (> deviation u0)
            (/ (* coverage deviation) threshold)
            u0
        )
    )
)

;; Read-only Functions
(define-read-only (get-policy (policy-id uint))
    (ok (map-get? weather-policies policy-id))
)

(define-read-only (get-reading (reading-id uint))
    (ok (map-get? weather-readings reading-id))
)

(define-read-only (get-farmer-policies (farmer principal))
    (ok (default-to (list) (map-get? farmer-policies farmer)))
)

(define-read-only (get-policy-readings (policy-id uint))
    (ok (default-to (list) (map-get? policy-readings policy-id)))
)

(define-read-only (is-oracle-verified (oracle principal))
    (ok (match (map-get? verified-oracles oracle)
        record (get is-active record)
        false
    ))
)

(define-read-only (get-contract-stats)
    (ok {
        total-policies: (var-get total-policies),
        total-payouts: (var-get total-payouts),
        total-premiums: (var-get total-premiums)
    })
)

;; Public Functions
(define-public (create-policy
    (farmer principal)
    (policy-type uint)
    (coverage-amount uint)
    (premium-paid uint)
    (duration-blocks uint)
    (rainfall-threshold-min uint)
    (rainfall-threshold-max uint)
    (location-lat int)
    (location-lon int)
)
    (let
        ((policy-id (var-get policy-nonce)))
        (asserts! (> coverage-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> duration-blocks u0) ERR-INVALID-AMOUNT)
        (asserts! (< rainfall-threshold-min rainfall-threshold-max) ERR-INVALID-THRESHOLD)
        
        (map-set weather-policies policy-id {
            farmer: farmer,
            insurer: tx-sender,
            policy-type: policy-type,
            coverage-amount: coverage-amount,
            premium-paid: premium-paid,
            start-block: stacks-block-height,
            end-block: (+ stacks-block-height duration-blocks),
            rainfall-threshold-min: rainfall-threshold-min,
            rainfall-threshold-max: rainfall-threshold-max,
            location-lat: location-lat,
            location-lon: location-lon,
            status: STATUS-ACTIVE,
            payout-triggered: false,
            payout-amount: u0
        })
        
        (map-set farmer-policies farmer
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? farmer-policies farmer)) policy-id)
                u50
            ))
        )
        
        (var-set policy-nonce (+ policy-id u1))
        (var-set total-policies (+ (var-get total-policies) u1))
        (var-set total-premiums (+ (var-get total-premiums) premium-paid))
        
        (ok policy-id)
    )
)

(define-public (submit-weather-reading
    (policy-id uint)
    (rainfall-amount uint)
    (temperature int)
    (reading-hash (buff 32))
)
    (let
        (
            (policy (unwrap! (map-get? weather-policies policy-id) ERR-POLICY-NOT-FOUND))
            (reading-id (var-get reading-nonce))
            (oracle-verified (default-to
                {name: "", is-active: false, verification-block: u0, total-readings: u0}
                (map-get? verified-oracles tx-sender)
            ))
        )
        (asserts! (get is-active oracle-verified) ERR-ORACLE-NOT-VERIFIED)
        (asserts! (is-policy-active policy-id) ERR-POLICY-EXPIRED)
        
        (map-set weather-readings reading-id {
            policy-id: policy-id,
            reading-block: stacks-block-height,
            rainfall-amount: rainfall-amount,
            temperature: temperature,
            oracle: tx-sender,
            verified: true,
            reading-hash: reading-hash
        })
        
        (map-set policy-readings policy-id
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? policy-readings policy-id)) reading-id)
                u200
            ))
        )
        
        (map-set verified-oracles tx-sender (merge oracle-verified {
            total-readings: (+ (get total-readings oracle-verified) u1)
        }))
        
        (var-set reading-nonce (+ reading-id u1))
        (ok reading-id)
    )
)

(define-public (trigger-payout (policy-id uint) (reading-id uint))
    (let
        (
            (policy (unwrap! (map-get? weather-policies policy-id) ERR-POLICY-NOT-FOUND))
            (reading (unwrap! (map-get? weather-readings reading-id) ERR-POLICY-NOT-FOUND))
        )
        (asserts! (or
            (is-eq tx-sender (get insurer policy))
            (is-eq tx-sender CONTRACT-OWNER)
        ) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status policy) STATUS-ACTIVE) ERR-POLICY-EXPIRED)
        (asserts! (not (get payout-triggered policy)) ERR-ALREADY-PAID)
        (asserts! (get verified reading) ERR-ORACLE-NOT-VERIFIED)
        
        (let
            ((threshold-breached (check-threshold-breach
                (get policy-type policy)
                (get rainfall-amount reading)
                (get rainfall-threshold-min policy)
                (get rainfall-threshold-max policy)
            )))
            
            (asserts! threshold-breached ERR-THRESHOLD-NOT-MET)
            
            (let
                ((payout-amt (calculate-payout
                    (get coverage-amount policy)
                    (if (is-eq (get policy-type policy) POLICY-DROUGHT)
                        (get rainfall-threshold-min policy)
                        (get rainfall-threshold-max policy)
                    )
                    (get rainfall-amount reading)
                    (get policy-type policy)
                )))
                
                (map-set weather-policies policy-id (merge policy {
                    status: STATUS-TRIGGERED,
                    payout-triggered: true,
                    payout-amount: payout-amt
                }))
                
                (var-set total-payouts (+ (var-get total-payouts) payout-amt))
                
                (ok payout-amt)
            )
        )
    )
)

(define-public (process-payout (policy-id uint))
    (let
        ((policy (unwrap! (map-get? weather-policies policy-id) ERR-POLICY-NOT-FOUND)))
        (asserts! (get payout-triggered policy) ERR-THRESHOLD-NOT-MET)
        (asserts! (is-eq (get status policy) STATUS-TRIGGERED) ERR-ALREADY-PAID)
        
        (map-set weather-policies policy-id (merge policy {
            status: STATUS-PAID
        }))
        
        (ok (get payout-amount policy))
    )
)

(define-public (register-oracle
    (oracle principal)
    (oracle-name (string-ascii 100))
)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        (map-set verified-oracles oracle {
            name: oracle-name,
            is-active: true,
            verification-block: stacks-block-height,
            total-readings: u0
        })
        
        (ok true)
    )
)

(define-public (deactivate-oracle (oracle principal))
    (let
        ((oracle-record (unwrap! (map-get? verified-oracles oracle) ERR-ORACLE-NOT-VERIFIED)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        
        (map-set verified-oracles oracle (merge oracle-record {
            is-active: false
        }))
        
        (ok true)
    )
)

(define-public (cancel-policy (policy-id uint))
    (let
        ((policy (unwrap! (map-get? weather-policies policy-id) ERR-POLICY-NOT-FOUND)))
        (asserts! (or
            (is-policy-owner policy-id tx-sender)
            (is-eq tx-sender (get insurer policy))
        ) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status policy) STATUS-ACTIVE) ERR-POLICY-EXPIRED)
        
        (map-set weather-policies policy-id (merge policy {
            status: STATUS-EXPIRED
        }))
        
        (ok true)
    )
)
