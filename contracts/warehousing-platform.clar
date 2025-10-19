;; Warehousing Platform Contract
;; Manages facility management, inventory control, order fulfillment, and value-added services

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u500))
(define-constant ERR-FACILITY-NOT-FOUND (err u501))
(define-constant ERR-ORDER-NOT-FOUND (err u502))
(define-constant ERR-INSUFFICIENT-CAPACITY (err u503))
(define-constant ERR-INVALID-STATUS (err u504))
(define-constant ERR-SERVICE-NOT-AVAILABLE (err u505))

;; Data variables
(define-data-var platform-manager principal tx-sender)
(define-data-var facility-counter uint u0)
(define-data-var order-counter uint u0)
(define-data-var service-counter uint u0)

;; Data maps
(define-map warehouse-facilities
  uint
  {
    facility-name: (string-ascii 40),
    location: (string-ascii 50),
    total-capacity: uint,
    available-capacity: uint,
    facility-type: (string-ascii 20),
    operational-status: (string-ascii 15),
    manager: principal,
    created-at: uint
  }
)

(define-map inventory-items
  { facility-id: uint, item-id: uint }
  {
    product-code: (string-ascii 30),
    quantity: uint,
    storage-location: (string-ascii 20),
    condition: (string-ascii 15),
    received-date: uint,
    expiry-date: (optional uint),
    handling-requirements: (string-ascii 30)
  }
)

(define-map fulfillment-orders
  uint
  {
    client-id: principal,
    facility-id: uint,
    order-type: (string-ascii 20),
    priority-level: uint,
    items-count: uint,
    status: (string-ascii 15),
    created-at: uint,
    estimated-completion: uint,
    assigned-staff: (optional principal)
  }
)

(define-map value-added-services
  uint
  {
    service-name: (string-ascii 40),
    description: (string-ascii 60),
    base-cost: uint,
    processing-time: uint,
    available: bool,
    facility-id: uint
  }
)

(define-map service-requests
  { order-id: uint, service-id: uint }
  {
    requested-by: principal,
    status: (string-ascii 15),
    estimated-cost: uint,
    completion-date: (optional uint),
    notes: (string-ascii 50)
  }
)

;; Private functions
(define-private (is-manager (caller principal))
  (is-eq caller (var-get platform-manager))
)

(define-private (is-facility-manager (caller principal) (facility-id uint))
  (let ((facility (map-get? warehouse-facilities facility-id)))
    (match facility
      some-facility (is-eq caller (get manager some-facility))
      false
    )
  )
)

(define-private (calculate-capacity-usage (facility-id uint))
  (let ((facility (map-get? warehouse-facilities facility-id)))
    (match facility
      some-facility (- (get total-capacity some-facility) (get available-capacity some-facility))
      u0
    )
  )
)

;; Public functions
(define-public (register-facility 
                 (facility-name (string-ascii 40))
                 (location (string-ascii 50))
                 (total-capacity uint)
                 (facility-type (string-ascii 20))
                 (manager principal))
  (let ((facility-id (+ (var-get facility-counter) u1)))
    (asserts! (is-manager tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set warehouse-facilities facility-id
      {
        facility-name: facility-name,
        location: location,
        total-capacity: total-capacity,
        available-capacity: total-capacity,
        facility-type: facility-type,
        operational-status: "active",
        manager: manager,
        created-at: stacks-block-height
      }
    )
    
    (var-set facility-counter facility-id)
    (ok facility-id)
  )
)

(define-public (add-inventory-item 
                 (facility-id uint)
                 (item-id uint)
                 (product-code (string-ascii 30))
                 (quantity uint)
                 (storage-location (string-ascii 20))
                 (handling-requirements (string-ascii 30)))
  (let ((facility (unwrap! (map-get? warehouse-facilities facility-id) ERR-FACILITY-NOT-FOUND)))
    (asserts! (or (is-manager tx-sender) 
                  (is-facility-manager tx-sender facility-id)) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get available-capacity facility) quantity) ERR-INSUFFICIENT-CAPACITY)
    
    (map-set inventory-items { facility-id: facility-id, item-id: item-id }
      {
        product-code: product-code,
        quantity: quantity,
        storage-location: storage-location,
        condition: "good",
        received-date: stacks-block-height,
        expiry-date: none,
        handling-requirements: handling-requirements
      }
    )
    
    ;; Update facility capacity
    (map-set warehouse-facilities facility-id
      (merge facility { 
        available-capacity: (- (get available-capacity facility) quantity)
      })
    )
    (ok true)
  )
)

(define-public (create-fulfillment-order 
                 (client-id principal)
                 (facility-id uint)
                 (order-type (string-ascii 20))
                 (priority-level uint)
                 (items-count uint))
  (let ((order-id (+ (var-get order-counter) u1))
        (facility (unwrap! (map-get? warehouse-facilities facility-id) ERR-FACILITY-NOT-FOUND)))
    
    (asserts! (is-eq (get operational-status facility) "active") ERR-INVALID-STATUS)
    
    (map-set fulfillment-orders order-id
      {
        client-id: client-id,
        facility-id: facility-id,
        order-type: order-type,
        priority-level: priority-level,
        items-count: items-count,
        status: "pending",
        created-at: stacks-block-height,
        estimated-completion: (+ stacks-block-height (* priority-level u10)),
        assigned-staff: none
      }
    )
    
    (var-set order-counter order-id)
    (ok order-id)
  )
)

(define-public (assign-order-staff (order-id uint) (staff-member principal))
  (let ((order (unwrap! (map-get? fulfillment-orders order-id) ERR-ORDER-NOT-FOUND)))
    (asserts! (or (is-manager tx-sender)
                  (is-facility-manager tx-sender (get facility-id order))) ERR-NOT-AUTHORIZED)
    
    (map-set fulfillment-orders order-id
      (merge order { 
        assigned-staff: (some staff-member),
        status: "in-progress"
      })
    )
    (ok true)
  )
)

(define-public (update-order-status 
                 (order-id uint)
                 (new-status (string-ascii 15)))
  (let ((order (unwrap! (map-get? fulfillment-orders order-id) ERR-ORDER-NOT-FOUND)))
    (asserts! (or (is-manager tx-sender)
                  (is-facility-manager tx-sender (get facility-id order))
                  (is-eq tx-sender (get client-id order))) ERR-NOT-AUTHORIZED)
    
    (map-set fulfillment-orders order-id
      (merge order { status: new-status })
    )
    (ok true)
  )
)

(define-public (add-value-added-service 
                 (facility-id uint)
                 (service-name (string-ascii 40))
                 (description (string-ascii 60))
                 (base-cost uint)
                 (processing-time uint))
  (let ((service-id (+ (var-get service-counter) u1)))
    (asserts! (or (is-manager tx-sender)
                  (is-facility-manager tx-sender facility-id)) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? warehouse-facilities facility-id)) ERR-FACILITY-NOT-FOUND)
    
    (map-set value-added-services service-id
      {
        service-name: service-name,
        description: description,
        base-cost: base-cost,
        processing-time: processing-time,
        available: true,
        facility-id: facility-id
      }
    )
    
    (var-set service-counter service-id)
    (ok service-id)
  )
)

(define-public (request-value-added-service 
                 (order-id uint)
                 (service-id uint)
                 (notes (string-ascii 50)))
  (let ((order (unwrap! (map-get? fulfillment-orders order-id) ERR-ORDER-NOT-FOUND))
        (service (unwrap! (map-get? value-added-services service-id) ERR-SERVICE-NOT-AVAILABLE)))
    
    (asserts! (is-eq tx-sender (get client-id order)) ERR-NOT-AUTHORIZED)
    (asserts! (get available service) ERR-SERVICE-NOT-AVAILABLE)
    
    (map-set service-requests { order-id: order-id, service-id: service-id }
      {
        requested-by: tx-sender,
        status: "requested",
        estimated-cost: (get base-cost service),
        completion-date: none,
        notes: notes
      }
    )
    (ok true)
  )
)

(define-public (update-facility-status 
                 (facility-id uint)
                 (new-status (string-ascii 15)))
  (let ((facility (unwrap! (map-get? warehouse-facilities facility-id) ERR-FACILITY-NOT-FOUND)))
    (asserts! (or (is-manager tx-sender)
                  (is-facility-manager tx-sender facility-id)) ERR-NOT-AUTHORIZED)
    
    (map-set warehouse-facilities facility-id
      (merge facility { operational-status: new-status })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-facility (facility-id uint))
  (map-get? warehouse-facilities facility-id)
)

(define-read-only (get-inventory-item (facility-id uint) (item-id uint))
  (map-get? inventory-items { facility-id: facility-id, item-id: item-id })
)

(define-read-only (get-order (order-id uint))
  (map-get? fulfillment-orders order-id)
)

(define-read-only (get-service (service-id uint))
  (map-get? value-added-services service-id)
)

(define-read-only (get-service-request (order-id uint) (service-id uint))
  (map-get? service-requests { order-id: order-id, service-id: service-id })
)

(define-read-only (get-platform-overview)
  {
    manager: (var-get platform-manager),
    total-facilities: (var-get facility-counter),
    total-orders: (var-get order-counter),
    total-services: (var-get service-counter)
  }
)


;; title: warehousing-platform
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

