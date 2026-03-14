;; title: craft_brewery_distribution_registry
;; version: 1.0.0
;; summary: Smart contract for Craft Brewery Distribution Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-INACTIVE u403)

(define-map breweries { brewery-id: uint } {
  name: (string-ascii 100),
  owner: principal,
  location: (string-ascii 100),
  created-at: uint,
  is-active: bool
})

(define-map distributors { distributor-id: uint } {
  name: (string-ascii 100),
  owner: principal,
  region: (string-ascii 100),
  created-at: uint,
  is-active: bool
})

(define-map distribution-routes { route-id: uint } {
  brewery-id: uint,
  distributor-id: uint,
  status: (string-ascii 20),
  created-at: uint,
  last-updated: uint
})

(define-data-var next-brewery-id uint u1)
(define-data-var next-distributor-id uint u1)
(define-data-var next-route-id uint u1)

(define-public (register-brewery (name (string-ascii 100)) (location (string-ascii 100)))
  (let ((brewery-id (var-get next-brewery-id)))
    (map-set breweries { brewery-id: brewery-id } {
      name: name,
      owner: tx-sender,
      location: location,
      created-at: burn-block-height,
      is-active: true
    })
    (var-set next-brewery-id (+ brewery-id u1))
    (ok brewery-id)
  )
)

(define-public (register-distributor (name (string-ascii 100)) (region (string-ascii 100)))
  (let ((distributor-id (var-get next-distributor-id)))
    (map-set distributors { distributor-id: distributor-id } {
      name: name,
      owner: tx-sender,
      region: region,
      created-at: burn-block-height,
      is-active: true
    })
    (var-set next-distributor-id (+ distributor-id u1))
    (ok distributor-id)
  )
)

(define-public (create-distribution-route (brewery-id uint) (distributor-id uint))
  (let ((route-id (var-get next-route-id))
        (brewery (map-get? breweries { brewery-id: brewery-id }))
        (distributor (map-get? distributors { distributor-id: distributor-id })))
    (if (and (is-some brewery) (is-some distributor))
      (let ((b (unwrap-panic brewery))
            (d (unwrap-panic distributor)))
        (if (and (is-eq (get owner b) tx-sender) (get is-active b) (get is-active d))
          (begin
            (map-set distribution-routes { route-id: route-id } {
              brewery-id: brewery-id,
              distributor-id: distributor-id,
              status: "active",
              created-at: burn-block-height,
              last-updated: burn-block-height
            })
            (var-set next-route-id (+ route-id u1))
            (ok route-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-brewery (brewery-id uint))
  (let ((brewery (map-get? breweries { brewery-id: brewery-id })))
    (if (is-some brewery)
      (let ((b (unwrap-panic brewery)))
        (if (is-eq (get owner b) tx-sender)
          (begin
            (map-set breweries { brewery-id: brewery-id } (merge b { is-active: false }))
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-route-status (route-id uint) (new-status (string-ascii 20)))
  (let ((route (map-get? distribution-routes { route-id: route-id })))
    (if (is-some route)
      (begin
        (map-set distribution-routes { route-id: route-id } (merge (unwrap-panic route) { last-updated: burn-block-height, status: new-status }))
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-brewery (brewery-id uint))
  (map-get? breweries { brewery-id: brewery-id })
)

(define-read-only (get-distributor (distributor-id uint))
  (map-get? distributors { distributor-id: distributor-id })
)

(define-read-only (get-distribution-route (route-id uint))
  (map-get? distribution-routes { route-id: route-id })
)
