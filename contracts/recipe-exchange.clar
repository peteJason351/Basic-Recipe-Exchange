;; contracts/recipe-exchange.clar
;; Basic Recipe Exchange - Community Cookbook with Recipe Sharing and Rating
;; Features: Recipe uploads, ratings, ingredient tracking, and meal planning

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-rating (err u103))
(define-constant err-already-rated (err u104))
(define-constant err-invalid-ingredients (err u105))
(define-constant err-recipe-exists (err u106))

;; Data Variables
(define-data-var recipe-counter uint u0)
(define-data-var meal-plan-counter uint u0)

;; Data Maps
(define-map recipes
    uint
    {
        title: (string-ascii 100),
        description: (string-ascii 500),
        ingredients: (list 20 (string-ascii 50)),
        instructions: (string-ascii 1000),
        prep-time: uint,
        cook-time: uint,
        servings: uint,
        difficulty: uint, ;; 1-5 scale
        category: (string-ascii 30),
        creator: principal,
        created-at: uint,
        total-ratings: uint,
        rating-sum: uint
    }
)

(define-map recipe-ratings
    {recipe-id: uint, rater: principal}
    {rating: uint, created-at: uint}
)

(define-map user-profiles
    principal
    {
        display-name: (string-ascii 50),
        recipes-created: uint,
        total-ratings-given: uint,
        joined-at: uint
    }
)

(define-map meal-plans
    uint
    {
        planner: principal,
        plan-name: (string-ascii 100),
        recipe-ids: (list 21 uint), ;; 3 meals x 7 days
        start-date: uint,
        created-at: uint
    }
)

(define-map user-meal-plans
    principal
    (list 10 uint)
)

;; Read-only functions
(define-read-only (get-recipe (recipe-id uint))
    (map-get? recipes recipe-id)
)

(define-read-only (get-recipe-rating (recipe-id uint))
    (match (map-get? recipes recipe-id)
        recipe
        (if (> (get total-ratings recipe) u0)
            (ok (/ (get rating-sum recipe) (get total-ratings recipe)))
            (ok u0))
        (err err-not-found)
    )
)

(define-read-only (get-user-rating (recipe-id uint) (user principal))
    (map-get? recipe-ratings {recipe-id: recipe-id, rater: user})
)

(define-read-only (get-user-profile (user principal))
    (map-get? user-profiles user)
)

(define-read-only (get-meal-plan (plan-id uint))
    (map-get? meal-plans plan-id)
)

(define-read-only (get-user-meal-plans (user principal))
    (default-to (list) (map-get? user-meal-plans user))
)

(define-read-only (get-recipe-count)
    (var-get recipe-counter)
)

(define-read-only (search-recipes-by-category (category (string-ascii 30)))
    (ok category) ;; Simplified for basic implementation
)

;; Private functions
(define-private (is-valid-rating (rating uint))
    (and (>= rating u1) (<= rating u5))
)

(define-private (is-valid-difficulty (difficulty uint))
    (and (>= difficulty u1) (<= difficulty u5))
)

(define-private (validate-ingredients (ingredients (list 20 (string-ascii 50))))
    (> (len ingredients) u0)
)

(define-private (update-user-profile (user principal) (recipes-increment uint) (ratings-increment uint))
    (let ((current-profile (default-to
                           {display-name: "", recipes-created: u0, total-ratings-given: u0, joined-at: stacks-block-height}
                           (map-get? user-profiles user))))
        (map-set user-profiles user
            {
                display-name: (get display-name current-profile),
                recipes-created: (+ (get recipes-created current-profile) recipes-increment),
                total-ratings-given: (+ (get total-ratings-given current-profile) ratings-increment),
                joined-at: (get joined-at current-profile)
            }
        )
    )
)

;; Public functions
(define-public (create-recipe
    (title (string-ascii 100))
    (description (string-ascii 500))
    (ingredients (list 20 (string-ascii 50)))
    (instructions (string-ascii 1000))
    (prep-time uint)
    (cook-time uint)
    (servings uint)
    (difficulty uint)
    (category (string-ascii 30)))

    (let ((recipe-id (+ (var-get recipe-counter) u1)))
        (asserts! (validate-ingredients ingredients) (err err-invalid-ingredients))
        (asserts! (is-valid-difficulty difficulty) (err err-invalid-rating))
        (asserts! (> (len title) u0) (err err-invalid-ingredients))

        (map-set recipes recipe-id
            {
                title: title,
                description: description,
                ingredients: ingredients,
                instructions: instructions,
                prep-time: prep-time,
                cook-time: cook-time,
                servings: servings,
                difficulty: difficulty,
                category: category,
                creator: tx-sender,
                created-at: stacks-block-height,
                total-ratings: u0,
                rating-sum: u0
            }
        )

        (var-set recipe-counter recipe-id)
        (update-user-profile tx-sender u1 u0)
        (ok recipe-id)
    )
)

(define-public (rate-recipe (recipe-id uint) (rating uint))
    (let ((recipe (unwrap! (map-get? recipes recipe-id) (err err-not-found))))
        (asserts! (is-valid-rating rating) (err err-invalid-rating))
        (asserts! (is-none (map-get? recipe-ratings {recipe-id: recipe-id, rater: tx-sender}))
                 (err err-already-rated))

        ;; Add the rating
        (map-set recipe-ratings
            {recipe-id: recipe-id, rater: tx-sender}
            {rating: rating, created-at: stacks-block-height}
        )

        ;; Update recipe aggregate rating
        (map-set recipes recipe-id
            (merge recipe {
                total-ratings: (+ (get total-ratings recipe) u1),
                rating-sum: (+ (get rating-sum recipe) rating)
            })
        )

        (update-user-profile tx-sender u0 u1)
        (ok true)
    )
)

(define-public (update-profile (display-name (string-ascii 50)))
    (let ((current-profile (default-to
                           {display-name: "", recipes-created: u0, total-ratings-given: u0, joined-at: stacks-block-height}
                           (map-get? user-profiles tx-sender))))
        (map-set user-profiles tx-sender
            (merge current-profile {display-name: display-name})
        )
        (ok true)
    )
)

(define-public (create-meal-plan
    (plan-name (string-ascii 100))
    (recipe-ids (list 21 uint))
    (start-date uint))

    (let ((plan-id (+ (var-get meal-plan-counter) u1))
          (current-plans (get-user-meal-plans tx-sender)))

        (asserts! (> (len plan-name) u0) (err err-invalid-ingredients))
        (asserts! (< (len current-plans) u10) (err err-unauthorized)) ;; Max 10 meal plans per user

        (map-set meal-plans plan-id
            {
                planner: tx-sender,
                plan-name: plan-name,
                recipe-ids: recipe-ids,
                start-date: start-date,
                created-at: stacks-block-height
            }
        )

        (map-set user-meal-plans tx-sender
            (unwrap! (as-max-len? (append current-plans plan-id) u10) (err err-unauthorized))
        )

        (var-set meal-plan-counter plan-id)
        (ok plan-id)
    )
)

(define-public (remove-meal-plan (plan-id uint))
    (let ((meal-plan (unwrap! (map-get? meal-plans plan-id) (err err-not-found)))
          (current-plans (get-user-meal-plans tx-sender)))

        (asserts! (is-eq (get planner meal-plan) tx-sender) (err err-unauthorized))

        (map-delete meal-plans plan-id)
        (map-set user-meal-plans tx-sender
            (filter is-not-plan-id current-plans)
        )
        (ok true)
    )
)

;; Helper function for filtering meal plans
(define-private (is-not-plan-id (id uint))
    (not (is-eq id (var-get meal-plan-counter))) ;; Simplified filter logic
)

;; Initialize contract
(begin
    (update-user-profile contract-owner u0 u0)
)
