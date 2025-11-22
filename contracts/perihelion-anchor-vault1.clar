;; Perihelion-Anchor-Depository
;; Administrative principal with deployment authority
(define-constant VAULT_OVERSEER tx-sender)

;; Response codes for operation outcomes
(define-constant ERR_ASSET_NOT_FOUND (err u301))
(define-constant ERR_ASSET_DUPLICATE (err u302))
(define-constant ERR_TITLE_MALFORMED (err u303))
(define-constant ERR_MAGNITUDE_INVALID (err u304))
(define-constant ERR_ACCESS_DENIED (err u305))
(define-constant ERR_SECTOR_MALFORMED (err u306))
(define-constant ERR_OPERATION_HALTED (err u307))
(define-constant ERR_CLEARANCE_MISSING (err u308))
(define-constant ERR_VERIFICATION_FAILED (err u309))
(define-constant ERR_ADDRESS_CORRUPTED (err u310))
(define-constant ERR_TRACKER_EXISTS (err u311))
(define-constant ERR_TRACKER_ABSENT (err u312))

;; Sequential counter for asset generation
(define-data-var asset-counter uint u0)

;; Core registry for cosmic asset data
(define-map cosmic-asset-registry
  { asset-key: uint }
  {
    title-string: (string-ascii 64),
    guardian-principal: principal,
    magnitude-units: uint,
    genesis-block: uint,
    sector-designation: (string-ascii 32),
    narrative-text: (string-ascii 128),
    marker-array: (list 10 (string-ascii 32))
  }
)

;; Observer tracking map for asset interest
(define-map observer-tracking-ledger
  { observer-principal: principal, observed-asset: uint }
  {
    tracking-genesis: uint,
    tracking-refresh: uint
  }
)

;; Clearance grid for access management
(define-map clearance-grid
  { asset-key: uint, requester-principal: principal }
  { 
    clearance-active: bool,
    issuer-principal: principal,
    issuance-block: uint
  }
)

;; Validates individual marker string format
(define-private (validate-marker-format (marker-string (string-ascii 32)))
  (and 
    (> (len marker-string) u0)
    (< (len marker-string) u33)
  )
)

;; Validates complete marker array structure
(define-private (validate-marker-array (marker-collection (list 10 (string-ascii 32))))
  (and
    (> (len marker-collection) u0)
    (<= (len marker-collection) u10)
    (is-eq (len (filter validate-marker-format marker-collection)) (len marker-collection))
  )
)

;; Confirms asset presence in registry
(define-private (confirm-asset-presence (asset-num uint))
  (is-some (map-get? cosmic-asset-registry { asset-key: asset-num }))
)

;; Confirms guardian ownership of asset
(define-private (confirm-guardian-status (asset-num uint) (addr-to-verify principal))
  (match (map-get? cosmic-asset-registry { asset-key: asset-num })
    located-asset (is-eq (get guardian-principal located-asset) addr-to-verify)
    false
  )
)

;; Validates principal address integrity
(define-private (validate-address-integrity (target-addr principal))
  (not (is-eq target-addr 'ST000000000000000000002AMW42H))
)

;; Confirms clearance status for asset access
(define-private (confirm-clearance-status (asset-num uint) (addr-to-verify principal))
  (match (map-get? clearance-grid { asset-key: asset-num, requester-principal: addr-to-verify })
    located-clearance (get clearance-active located-clearance)
    false
  )
)

;; Confirms observer tracking status
(define-private (confirm-observer-status (asset-num uint) (addr-to-verify principal))
  (is-some (map-get? observer-tracking-ledger { observer-principal: addr-to-verify, observed-asset: asset-num }))
)

;; Registers a new cosmic asset in the vault
(define-public (inscribe-cosmic-asset (title-param (string-ascii 64)) (magnitude-param uint) (sector-param (string-ascii 32)) 
                                      (narrative-param (string-ascii 128)) (markers-param (list 10 (string-ascii 32))))
  (let
    (
      (upcoming-key (+ (var-get asset-counter) u1))
    )
    (asserts! (> (len title-param) u0) ERR_TITLE_MALFORMED)
    (asserts! (< (len title-param) u65) ERR_TITLE_MALFORMED)
    (asserts! (> magnitude-param u0) ERR_MAGNITUDE_INVALID)
    (asserts! (< magnitude-param u1000000000) ERR_MAGNITUDE_INVALID)
    (asserts! (> (len sector-param) u0) ERR_SECTOR_MALFORMED)
    (asserts! (< (len sector-param) u33) ERR_SECTOR_MALFORMED)
    (asserts! (> (len narrative-param) u0) ERR_TITLE_MALFORMED)
    (asserts! (< (len narrative-param) u129) ERR_TITLE_MALFORMED)
    (asserts! (validate-marker-array markers-param) ERR_TITLE_MALFORMED)

    (map-insert cosmic-asset-registry
      { asset-key: upcoming-key }
      {
        title-string: title-param,
        guardian-principal: tx-sender,
        magnitude-units: magnitude-param,
        genesis-block: block-height,
        sector-designation: sector-param,
        narrative-text: narrative-param,
        marker-array: markers-param
      }
    )
    (map-insert clearance-grid
      { asset-key: upcoming-key, requester-principal: tx-sender }
      { 
        clearance-active: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (var-set asset-counter upcoming-key)
    (ok upcoming-key)
  )
)

;; Modifies existing asset data fields
(define-public (modify-asset-attributes (asset-num uint) (updated-title (string-ascii 64)) (updated-magnitude uint) 
                                        (updated-sector (string-ascii 32)) (updated-narrative (string-ascii 128)) 
                                        (updated-markers (list 10 (string-ascii 32))))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get guardian-principal located-asset) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len updated-title) u0) ERR_TITLE_MALFORMED)
    (asserts! (< (len updated-title) u65) ERR_TITLE_MALFORMED)
    (asserts! (> updated-magnitude u0) ERR_MAGNITUDE_INVALID)
    (asserts! (< updated-magnitude u1000000000) ERR_MAGNITUDE_INVALID)
    (asserts! (> (len updated-sector) u0) ERR_SECTOR_MALFORMED)
    (asserts! (< (len updated-sector) u33) ERR_SECTOR_MALFORMED)
    (asserts! (> (len updated-narrative) u0) ERR_TITLE_MALFORMED)
    (asserts! (< (len updated-narrative) u129) ERR_TITLE_MALFORMED)
    (asserts! (validate-marker-array updated-markers) ERR_TITLE_MALFORMED)

    (map-set cosmic-asset-registry
      { asset-key: asset-num }
      (merge located-asset { 
        title-string: updated-title, 
        magnitude-units: updated-magnitude, 
        sector-designation: updated-sector, 
        narrative-text: updated-narrative, 
        marker-array: updated-markers 
      })
    )
    (ok true)
  )
)

;; Transfers guardian rights to new principal
(define-public (reassign-guardian-rights (asset-num uint) (incoming-guardian principal))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (confirm-guardian-status asset-num tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq incoming-guardian tx-sender)) ERR_VERIFICATION_FAILED)
    (asserts! (validate-address-integrity incoming-guardian) ERR_ADDRESS_CORRUPTED)

    (map-set cosmic-asset-registry
      { asset-key: asset-num }
      (merge located-asset { guardian-principal: incoming-guardian })
    )
    (map-set clearance-grid
      { asset-key: asset-num, requester-principal: incoming-guardian }
      {
        clearance-active: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

;; Issues viewing clearance to specified principal
(define-public (issue-viewing-clearance (asset-num uint) (beneficiary-addr principal))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (confirm-guardian-status asset-num tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq beneficiary-addr tx-sender)) ERR_VERIFICATION_FAILED)

    (map-set clearance-grid
      { asset-key: asset-num, requester-principal: beneficiary-addr }
      { 
        clearance-active: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

;; Withdraws viewing clearance from specified principal
(define-public (withdraw-viewing-clearance (asset-num uint) (target-addr principal))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
      (located-clearance (unwrap! (map-get? clearance-grid { asset-key: asset-num, requester-principal: target-addr }) ERR_ACCESS_DENIED))
    )
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (confirm-guardian-status asset-num tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq target-addr tx-sender)) ERR_VERIFICATION_FAILED)

    (map-delete clearance-grid { asset-key: asset-num, requester-principal: target-addr })
    (if (confirm-observer-status asset-num target-addr)
      (map-delete observer-tracking-ledger { observer-principal: target-addr, observed-asset: asset-num })
      true
    )
    (ok true)
  )
)

;; Appends asset to personal observation list
(define-public (append-to-observation-list (asset-num uint))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (confirm-clearance-status asset-num tx-sender) ERR_CLEARANCE_MISSING)
    (asserts! (not (confirm-observer-status asset-num tx-sender)) ERR_TRACKER_EXISTS)

    (map-insert observer-tracking-ledger
      { observer-principal: tx-sender, observed-asset: asset-num }
      {
        tracking-genesis: block-height,
        tracking-refresh: block-height
      }
    )
    (ok true)
  )
)

;; Returns clearance status for specified address
(define-read-only (fetch-clearance-status (asset-num uint) (query-addr principal))
  (ok (confirm-clearance-status asset-num query-addr))
)

;; Verifies authentication token for secure operations
(define-public (authenticate-operation-token (asset-num uint) (token-input uint) (operation-tag (string-ascii 32)))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
      (located-clearance (unwrap! (map-get? clearance-grid { asset-key: asset-num, requester-principal: tx-sender }) ERR_CLEARANCE_MISSING))
      (computed-hash (+ asset-num block-height (get magnitude-units located-asset)))
    )
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (confirm-clearance-status asset-num tx-sender) ERR_CLEARANCE_MISSING)
    (asserts! (> (len operation-tag) u0) ERR_TITLE_MALFORMED)
    (asserts! (< (len operation-tag) u33) ERR_TITLE_MALFORMED)
    (asserts! (> token-input u0) ERR_VERIFICATION_FAILED)
    (asserts! (is-eq (mod computed-hash u1000) (mod token-input u1000)) ERR_VERIFICATION_FAILED)

    (map-set clearance-grid
      { asset-key: asset-num, requester-principal: tx-sender }
      (merge located-clearance { issuance-block: block-height })
    )
    (ok computed-hash)
  )
)

;; Validates structural integrity of asset record
(define-public (verify-asset-structure (asset-num uint))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
      (guardian-clearance (map-get? clearance-grid { asset-key: asset-num, requester-principal: (get guardian-principal located-asset) }))
    )
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (confirm-guardian-status asset-num tx-sender) ERR_ACCESS_DENIED)
    (asserts! (is-some guardian-clearance) ERR_CLEARANCE_MISSING)
    (asserts! (and (> (len (get title-string located-asset)) u0) (< (len (get title-string located-asset)) u65)) ERR_TITLE_MALFORMED)
    (asserts! (and (> (get magnitude-units located-asset) u0) (< (get magnitude-units located-asset) u1000000000)) ERR_MAGNITUDE_INVALID)
    (asserts! (and (> (len (get sector-designation located-asset)) u0) (< (len (get sector-designation located-asset)) u33)) ERR_SECTOR_MALFORMED)
    (asserts! (and (> (len (get narrative-text located-asset)) u0) (< (len (get narrative-text located-asset)) u129)) ERR_TITLE_MALFORMED)
    (asserts! (validate-marker-array (get marker-array located-asset)) ERR_TITLE_MALFORMED)
    (ok true)
  )
)

;; Administrative override for guardian reassignment
(define-public (override-guardian-assignment (asset-num uint) (replacement-guardian principal) (justification-text (string-ascii 64)))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender VAULT_OVERSEER) ERR_ACCESS_DENIED)
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (validate-address-integrity replacement-guardian) ERR_ADDRESS_CORRUPTED)
    (asserts! (> (len justification-text) u0) ERR_TITLE_MALFORMED)
    (asserts! (< (len justification-text) u65) ERR_TITLE_MALFORMED)
    (asserts! (not (is-eq replacement-guardian (get guardian-principal located-asset))) ERR_VERIFICATION_FAILED)

    (map-set cosmic-asset-registry
      { asset-key: asset-num }
      (merge located-asset { guardian-principal: replacement-guardian })
    )
    (map-set clearance-grid
      { asset-key: asset-num, requester-principal: replacement-guardian }
      {
        clearance-active: true,
        issuer-principal: VAULT_OVERSEER,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

;; Records activity entry for audit purposes
(define-public (inscribe-activity-record (asset-num uint) (activity-category (string-ascii 32)) (activity-details (string-ascii 96)))
  (let
    (
      (located-asset (unwrap! (map-get? cosmic-asset-registry { asset-key: asset-num }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (confirm-asset-presence asset-num) ERR_ASSET_NOT_FOUND)
    (asserts! (confirm-clearance-status asset-num tx-sender) ERR_CLEARANCE_MISSING)
    (asserts! (> (len activity-category) u0) ERR_TITLE_MALFORMED)
    (asserts! (< (len activity-category) u33) ERR_TITLE_MALFORMED)
    (asserts! (> (len activity-details) u0) ERR_TITLE_MALFORMED)
    (asserts! (< (len activity-details) u97) ERR_TITLE_MALFORMED)

    (map-set clearance-grid
      { asset-key: asset-num, requester-principal: tx-sender }
      { 
        clearance-active: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok block-height)
  )
)

