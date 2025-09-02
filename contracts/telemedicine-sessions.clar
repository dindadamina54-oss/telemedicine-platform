;; telemedicine-sessions
;; Virtual healthcare platform with appointment scheduling, prescription management, 
;; insurance verification, and secure session tracking

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_STATUS (err u400))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u402))
(define-constant ERR_SESSION_EXPIRED (err u410))

;; Session status constants
(define-constant STATUS_SCHEDULED u1)
(define-constant STATUS_IN_PROGRESS u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_CANCELLED u4)

;; Insurance status constants
(define-constant INSURANCE_PENDING u1)
(define-constant INSURANCE_VERIFIED u2)
(define-constant INSURANCE_REJECTED u3)

;; data vars
(define-data-var session-counter uint u0)
(define-data-var prescription-counter uint u0)

;; Patient information
(define-map patients
    principal
    {
        name: (string-ascii 100),
        insurance-id: (string-ascii 50),
        insurance-status: uint,
        registration-block: uint
    }
)

;; Healthcare provider information
(define-map providers
    principal
    {
        name: (string-ascii 100),
        specialty: (string-ascii 50),
        license-number: (string-ascii 30),
        is-active: bool
    }
)

;; Telemedicine sessions
(define-map sessions
    uint
    {
        patient: principal,
        provider: principal,
        scheduled-time: uint,
        duration-minutes: uint,
        status: uint,
        session-fee: uint,
        video-room-id: (string-ascii 50),
        notes: (string-ascii 500),
        created-at: uint
    }
)

;; Prescriptions
(define-map prescriptions
    uint
    {
        session-id: uint,
        patient: principal,
        provider: principal,
        medication: (string-ascii 100),
        dosage: (string-ascii 50),
        instructions: (string-ascii 200),
        issued-at: uint,
        valid-until: uint
    }
)

;; Insurance verifications
(define-map insurance-verifications
    { patient: principal, session-id: uint }
    {
        coverage-amount: uint,
        copay-amount: uint,
        verified-at: uint,
        verification-code: (string-ascii 20)
    }
)

;; Patient session history
(define-map patient-sessions
    { patient: principal, session-index: uint }
    uint
)

;; Provider session history
(define-map provider-sessions
    { provider: principal, session-index: uint }
    uint
)

;; private functions
(define-private (is-valid-session-status (status uint))
    (or (is-eq status STATUS_SCHEDULED)
        (is-eq status STATUS_IN_PROGRESS)
        (is-eq status STATUS_COMPLETED)
        (is-eq status STATUS_CANCELLED))
)

(define-private (can-modify-session (session-id uint) (caller principal))
    (match (map-get? sessions session-id)
        session-data
        (or (is-eq caller (get patient session-data))
            (is-eq caller (get provider session-data))
            (is-eq caller CONTRACT_OWNER))
        false
    )
)

(define-private (is-session-active (session-id uint))
    (match (map-get? sessions session-id)
        session-data
        (or (is-eq (get status session-data) STATUS_SCHEDULED)
            (is-eq (get status session-data) STATUS_IN_PROGRESS))
        false
    )
)

;; public functions

;; Register as patient
(define-public (register-patient (name (string-ascii 100)) (insurance-id (string-ascii 50)))
    (begin
        (map-set patients tx-sender {
            name: name,
            insurance-id: insurance-id,
            insurance-status: INSURANCE_PENDING,
            registration-block: stacks-block-height
        })
        (ok true)
    )
)

;; Register as healthcare provider
(define-public (register-provider (name (string-ascii 100)) (specialty (string-ascii 50)) (license-number (string-ascii 30)))
    (begin
        (map-set providers tx-sender {
            name: name,
            specialty: specialty,
            license-number: license-number,
            is-active: true
        })
        (ok true)
    )
)

;; Schedule a telemedicine session
(define-public (schedule-session (provider principal) (scheduled-time uint) (duration-minutes uint) (session-fee uint))
    (let ((session-id (+ (var-get session-counter) u1))
          (video-room-id (int-to-ascii session-id)))
        (asserts! (is-some (map-get? patients tx-sender)) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? providers provider)) ERR_NOT_FOUND)
        (asserts! (> scheduled-time stacks-block-height) ERR_INVALID_STATUS)
        (asserts! (> duration-minutes u0) ERR_INVALID_STATUS)
        
        (map-set sessions session-id {
            patient: tx-sender,
            provider: provider,
            scheduled-time: scheduled-time,
            duration-minutes: duration-minutes,
            status: STATUS_SCHEDULED,
            session-fee: session-fee,
            video-room-id: video-room-id,
            notes: "",
            created-at: stacks-block-height
        })
        
        (var-set session-counter session-id)
        (ok session-id)
    )
)

;; Update session status
(define-public (update-session-status (session-id uint) (new-status uint))
    (begin
        (asserts! (can-modify-session session-id tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-valid-session-status new-status) ERR_INVALID_STATUS)
        
        (match (map-get? sessions session-id)
            session-data
            (begin
                (map-set sessions session-id (merge session-data { status: new-status }))
                (ok true)
            )
            ERR_NOT_FOUND
        )
    )
)

;; Add session notes (provider only)
(define-public (add-session-notes (session-id uint) (notes (string-ascii 500)))
    (match (map-get? sessions session-id)
        session-data
        (begin
            (asserts! (is-eq tx-sender (get provider session-data)) ERR_UNAUTHORIZED)
            (map-set sessions session-id (merge session-data { notes: notes }))
            (ok true)
        )
        ERR_NOT_FOUND
    )
)

;; Issue prescription (provider only)
(define-public (issue-prescription (session-id uint) (medication (string-ascii 100)) (dosage (string-ascii 50)) (instructions (string-ascii 200)) (valid-days uint))
    (let ((prescription-id (+ (var-get prescription-counter) u1)))
        (match (map-get? sessions session-id)
            session-data
            (begin
                (asserts! (is-eq tx-sender (get provider session-data)) ERR_UNAUTHORIZED)
                (asserts! (is-eq (get status session-data) STATUS_COMPLETED) ERR_INVALID_STATUS)
                
                (map-set prescriptions prescription-id {
                    session-id: session-id,
                    patient: (get patient session-data),
                    provider: tx-sender,
                    medication: medication,
                    dosage: dosage,
                    instructions: instructions,
                    issued-at: stacks-block-height,
                    valid-until: (+ stacks-block-height valid-days)
                })
                
                (var-set prescription-counter prescription-id)
                (ok prescription-id)
            )
            ERR_NOT_FOUND
        )
    )
)

;; Verify insurance coverage
(define-public (verify-insurance (patient principal) (session-id uint) (coverage-amount uint) (copay-amount uint) (verification-code (string-ascii 20)))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? sessions session-id)) ERR_NOT_FOUND)
        
        (map-set insurance-verifications { patient: patient, session-id: session-id } {
            coverage-amount: coverage-amount,
            copay-amount: copay-amount,
            verified-at: stacks-block-height,
            verification-code: verification-code
        })
        
        ;; Update patient insurance status
        (match (map-get? patients patient)
            patient-data
            (map-set patients patient (merge patient-data { insurance-status: INSURANCE_VERIFIED }))
            false
        )
        
        (ok true)
    )
)

;; Process session payment
(define-public (process-payment (session-id uint))
    (match (map-get? sessions session-id)
        session-data
        (begin
            (asserts! (is-eq tx-sender (get patient session-data)) ERR_UNAUTHORIZED)
            (asserts! (is-session-active session-id) ERR_INVALID_STATUS)
            
            ;; In a real implementation, this would integrate with STX payment
            ;; For now, we just mark the session as paid
            (ok (get session-fee session-data))
        )
        ERR_NOT_FOUND
    )
)

;; read only functions

;; Get session details
(define-read-only (get-session (session-id uint))
    (map-get? sessions session-id)
)

;; Get patient information
(define-read-only (get-patient (patient principal))
    (map-get? patients patient)
)

;; Get provider information
(define-read-only (get-provider (provider principal))
    (map-get? providers provider)
)

;; Get prescription details
(define-read-only (get-prescription (prescription-id uint))
    (map-get? prescriptions prescription-id)
)

;; Get insurance verification
(define-read-only (get-insurance-verification (patient principal) (session-id uint))
    (map-get? insurance-verifications { patient: patient, session-id: session-id })
)

;; Get session counter
(define-read-only (get-session-counter)
    (var-get session-counter)
)

;; Get prescription counter
(define-read-only (get-prescription-counter)
    (var-get prescription-counter)
)

;; Check if prescription is valid
(define-read-only (is-prescription-valid (prescription-id uint))
    (match (map-get? prescriptions prescription-id)
        prescription-data
        (<= stacks-block-height (get valid-until prescription-data))
        false
    )
)
