;; Rift-Guardian-Compendium
;; Operation result codes
(define-constant ERR_ASSET_NOT_FOUND (err u301))
(define-constant ERR_ALREADY_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_WEIGHT_OUT_OF_BOUNDS (err u304))
(define-constant ERR_NOT_AUTHORIZED (err u305))
(define-constant ERR_BAD_POSITION (err u306))
(define-constant ERR_BLOCKED_OP (err u307))
(define-constant ERR_ACCESS_DENIED (err u308))
(define-constant ERR_CHECK_FAILED (err u309))
(define-constant ERR_BAD_ADDR (err u310))
(define-constant ERR_WATCH_EXISTS (err u311))
(define-constant ERR_NOT_WATCHED (err u312))

;; Counter for asset identifiers
(define-data-var ledger-counter uint u0)

;; Core asset storage structure
(define-map vault-assets
  { asset-key: uint }
  {
    asset-title: (string-ascii 64),
    keeper-principal: principal,
    weight-value: uint,
    creation-block: uint,
    position-tag: (string-ascii 32),
    detail-text: (string-ascii 128),
    trait-tags: (list 10 (string-ascii 32))
  }
)

;; Observer tracking structure
(define-map observer-registry
  { observer-addr: principal, observed-asset: uint }
  {
    observe-start: uint,
    observe-refresh: uint
  }
)

;; Access control structure
(define-map access-ledger
  { asset-key: uint, accessor-addr: principal }
  { 
    access-granted: bool,
    grantor-addr: principal,
    grant-block: uint
  }
)

;; Protocol deployer reference
(define-constant VAULT_MASTER tx-sender)

;; Provide access rights to another principal
(define-public (provide-access-rights (key uint) (beneficiary principal))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-is-keeper? key tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq beneficiary tx-sender)) ERR_CHECK_FAILED)

    (map-set access-ledger
      { asset-key: key, accessor-addr: beneficiary }
      { 
        access-granted: true,
        grantor-addr: tx-sender,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

;; Remove access rights from a principal
(define-public (remove-access-rights (key uint) (revokee principal))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
      (access-record (unwrap! (map-get? access-ledger { asset-key: key, accessor-addr: revokee }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-is-keeper? key tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq revokee tx-sender)) ERR_CHECK_FAILED)

    (map-delete access-ledger { asset-key: key, accessor-addr: revokee })
    (if (asset-observed? key revokee)
      (map-delete observer-registry { observer-addr: revokee, observed-asset: key })
      true
    )
    (ok true)
  )
)

;; Register as observer for an asset
(define-public (register-observation (key uint))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-has-access? key tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (asset-observed? key tx-sender)) ERR_WATCH_EXISTS)

    (map-insert observer-registry
      { observer-addr: tx-sender, observed-asset: key }
      {
        observe-start: block-height,
        observe-refresh: block-height
      }
    )
    (ok true)
  )
)


;; Internal check for trait validity
(define-private (trait-valid? (trait (string-ascii 32)))
  (and 
    (> (len trait) u0)
    (< (len trait) u33)
  )
)

;; Internal check for trait list validity
(define-private (traits-list-valid? (traits (list 10 (string-ascii 32))))
  (and
    (> (len traits) u0)
    (<= (len traits) u10)
    (is-eq (len (filter trait-valid? traits)) (len traits))
  )
)

;; Check if asset record exists
(define-private (asset-registered? (key uint))
  (is-some (map-get? vault-assets { asset-key: key }))
)

;; Check if caller is the keeper
(define-private (caller-is-keeper? (key uint) (caller principal))
  (match (map-get? vault-assets { asset-key: key })
    asset-record (is-eq (get keeper-principal asset-record) caller)
    false
  )
)

;; Validate principal is not burn address
(define-private (principal-valid? (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check if caller has access rights
(define-private (caller-has-access? (key uint) (caller principal))
  (match (map-get? access-ledger { asset-key: key, accessor-addr: caller })
    access-record (get access-granted access-record)
    false
  )
)

;; Check if asset is being observed
(define-private (asset-observed? (key uint) (observer principal))
  (is-some (map-get? observer-registry { observer-addr: observer, observed-asset: key }))
)

;; Query access state for an asset and requester
(define-read-only (get-access-state (key uint) (requester principal))
  (ok (caller-has-access? key requester))
)

;; Create new asset entry in vault
(define-public (create-vault-asset (title (string-ascii 64)) (weight uint) (position (string-ascii 32)) 
                                   (detail (string-ascii 128)) (traits (list 10 (string-ascii 32))))
  (let
    (
      (next-key (+ (var-get ledger-counter) u1))
    )
    (asserts! (> (len title) u0) ERR_INVALID_NAME)
    (asserts! (< (len title) u65) ERR_INVALID_NAME)
    (asserts! (> weight u0) ERR_WEIGHT_OUT_OF_BOUNDS)
    (asserts! (< weight u1000000000) ERR_WEIGHT_OUT_OF_BOUNDS)
    (asserts! (> (len position) u0) ERR_BAD_POSITION)
    (asserts! (< (len position) u33) ERR_BAD_POSITION)
    (asserts! (> (len detail) u0) ERR_INVALID_NAME)
    (asserts! (< (len detail) u129) ERR_INVALID_NAME)
    (asserts! (traits-list-valid? traits) ERR_INVALID_NAME)

    (map-insert vault-assets
      { asset-key: next-key }
      {
        asset-title: title,
        keeper-principal: tx-sender,
        weight-value: weight,
        creation-block: block-height,
        position-tag: position,
        detail-text: detail,
        trait-tags: traits
      }
    )
    (map-insert access-ledger
      { asset-key: next-key, accessor-addr: tx-sender }
      { 
        access-granted: true,
        grantor-addr: tx-sender,
        grant-block: block-height
      }
    )
    (var-set ledger-counter next-key)
    (ok next-key)
  )
)

;; Modify existing asset properties
(define-public (modify-asset-properties (key uint) (updated-title (string-ascii 64)) (updated-weight uint) 
                                        (updated-position (string-ascii 32)) (updated-detail (string-ascii 128)) 
                                        (updated-traits (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get keeper-principal asset-record) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len updated-title) u0) ERR_INVALID_NAME)
    (asserts! (< (len updated-title) u65) ERR_INVALID_NAME)
    (asserts! (> updated-weight u0) ERR_WEIGHT_OUT_OF_BOUNDS)
    (asserts! (< updated-weight u1000000000) ERR_WEIGHT_OUT_OF_BOUNDS)
    (asserts! (> (len updated-position) u0) ERR_BAD_POSITION)
    (asserts! (< (len updated-position) u33) ERR_BAD_POSITION)
    (asserts! (> (len updated-detail) u0) ERR_INVALID_NAME)
    (asserts! (< (len updated-detail) u129) ERR_INVALID_NAME)
    (asserts! (traits-list-valid? updated-traits) ERR_INVALID_NAME)

    (map-set vault-assets
      { asset-key: key }
      (merge asset-record { 
        asset-title: updated-title, 
        weight-value: updated-weight, 
        position-tag: updated-position, 
        detail-text: updated-detail, 
        trait-tags: updated-traits 
      })
    )
    (ok true)
  )
)

;; Reassign keeper responsibility to another principal
(define-public (reassign-keeper (key uint) (successor principal))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-is-keeper? key tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq successor tx-sender)) ERR_CHECK_FAILED)
    (asserts! (principal-valid? successor) ERR_BAD_ADDR)

    (map-set vault-assets
      { asset-key: key }
      (merge asset-record { keeper-principal: successor })
    )
    (map-set access-ledger
      { asset-key: key, accessor-addr: successor }
      {
        access-granted: true,
        grantor-addr: tx-sender,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

;; Verify asset data consistency
(define-public (verify-asset-consistency (key uint))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
      (keeper-access (map-get? access-ledger { asset-key: key, accessor-addr: (get keeper-principal asset-record) }))
    )
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-is-keeper? key tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-some keeper-access) ERR_ACCESS_DENIED)
    (asserts! (and (> (len (get asset-title asset-record)) u0) (< (len (get asset-title asset-record)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get weight-value asset-record) u0) (< (get weight-value asset-record) u1000000000)) ERR_WEIGHT_OUT_OF_BOUNDS)
    (asserts! (and (> (len (get position-tag asset-record)) u0) (< (len (get position-tag asset-record)) u33)) ERR_BAD_POSITION)
    (asserts! (and (> (len (get detail-text asset-record)) u0) (< (len (get detail-text asset-record)) u129)) ERR_INVALID_NAME)
    (asserts! (traits-list-valid? (get trait-tags asset-record)) ERR_INVALID_NAME)
    (ok true)
  )
)

;; Execute challenge-response authentication
(define-public (execute-challenge-auth (key uint) (challenge uint) (op-tag (string-ascii 32)))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
      (access-record (unwrap! (map-get? access-ledger { asset-key: key, accessor-addr: tx-sender }) ERR_ACCESS_DENIED))
      (hash-result (+ key block-height (get weight-value asset-record)))
    )
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-has-access? key tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len op-tag) u0) ERR_INVALID_NAME)
    (asserts! (< (len op-tag) u33) ERR_INVALID_NAME)
    (asserts! (> challenge u0) ERR_CHECK_FAILED)
    (asserts! (is-eq (mod hash-result u1000) (mod challenge u1000)) ERR_CHECK_FAILED)

    (map-set access-ledger
      { asset-key: key, accessor-addr: tx-sender }
      (merge access-record { grant-block: block-height })
    )
    (ok hash-result)
  )
)

;; Generate activity log entry
(define-public (generate-activity-log (key uint) (event-type (string-ascii 32)) (event-info (string-ascii 96)))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (caller-has-access? key tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len event-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len event-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len event-info) u0) ERR_INVALID_NAME)
    (asserts! (< (len event-info) u97) ERR_INVALID_NAME)

    (map-set access-ledger
      { asset-key: key, accessor-addr: tx-sender }
      { 
        access-granted: true,
        grantor-addr: tx-sender,
        grant-block: block-height
      }
    )
    (ok block-height)
  )
)

;; Administrative keeper override function
(define-public (admin-keeper-override (key uint) (new-keeper principal) (reason (string-ascii 64)))
  (let
    (
      (asset-record (unwrap! (map-get? vault-assets { asset-key: key }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender VAULT_MASTER) ERR_NOT_AUTHORIZED)
    (asserts! (asset-registered? key) ERR_ASSET_NOT_FOUND)
    (asserts! (principal-valid? new-keeper) ERR_BAD_ADDR)
    (asserts! (> (len reason) u0) ERR_INVALID_NAME)
    (asserts! (< (len reason) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-keeper (get keeper-principal asset-record))) ERR_CHECK_FAILED)

    (map-set vault-assets
      { asset-key: key }
      (merge asset-record { keeper-principal: new-keeper })
    )
    (map-set access-ledger
      { asset-key: key, accessor-addr: new-keeper }
      {
        access-granted: true,
        grantor-addr: VAULT_MASTER,
        grant-block: block-height
      }
    )
    (ok true)
  )
)

