;; Talent Management Contract
;; Manages actor databases, audition coordination, and booking services

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-TALENT-NOT-FOUND (err u101))
(define-constant ERR-AUDITION-NOT-FOUND (err u102))
(define-constant ERR-BOOKING-NOT-FOUND (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-UNAVAILABLE (err u106))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Status constants
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-INACTIVE u2)
(define-constant STATUS-PENDING u3)
(define-constant STATUS-CONFIRMED u4)
(define-constant STATUS-CANCELLED u5)

;; Data variables
(define-data-var talent-counter uint u0)
(define-data-var audition-counter uint u0)
(define-data-var booking-counter uint u0)

;; Talent profiles map
(define-map talent-profiles
  { talent-id: uint }
  {
    actor: principal,
    name: (string-ascii 100),
    age: uint,
    experience-years: uint,
    skills: (list 10 (string-ascii 50)),
    hourly-rate: uint,
    availability-status: uint,
    rating: uint,
    total-bookings: uint
  }
)

;; Audition listings map
(define-map auditions
  { audition-id: uint }
  {
    casting-director: principal,
    project-name: (string-ascii 100),
    role-description: (string-ascii 200),
    required-skills: (list 5 (string-ascii 50)),
    audition-date: uint,
    compensation: uint,
    status: uint,
    applications-count: uint
  }
)

;; Audition applications map
(define-map audition-applications
  { audition-id: uint, talent-id: uint }
  {
    application-date: uint,
    status: uint,
    notes: (string-ascii 200)
  }
)

;; Bookings map
(define-map bookings
  { booking-id: uint }
  {
    talent-id: uint,
    client: principal,
    project-name: (string-ascii 100),
    start-date: uint,
    end-date: uint,
    total-compensation: uint,
    status: uint,
    created-at: uint
  }
)

;; Availability calendar map
(define-map availability-calendar
  { talent-id: uint, date: uint }
  {
    is-available: bool,
    notes: (string-ascii 100)
  }
)

;; Register new talent profile
(define-public (register-talent (name (string-ascii 100)) (age uint) (experience-years uint) (skills (list 10 (string-ascii 50))) (hourly-rate uint))
  (let
    (
      (talent-id (+ (var-get talent-counter) u1))
    )
    (asserts! (> (len name) u0) ERR-INVALID-STATUS)
    (asserts! (> hourly-rate u0) ERR-INVALID-STATUS)
    (asserts! (< age u100) ERR-INVALID-STATUS)
    
    (map-set talent-profiles
      { talent-id: talent-id }
      {
        actor: tx-sender,
        name: name,
        age: age,
        experience-years: experience-years,
        skills: skills,
        hourly-rate: hourly-rate,
        availability-status: STATUS-ACTIVE,
        rating: u50,
        total-bookings: u0
      }
    )
    
    (var-set talent-counter talent-id)
    (ok talent-id)
  )
)

;; Create new audition listing
(define-public (create-audition (project-name (string-ascii 100)) (role-description (string-ascii 200)) (required-skills (list 5 (string-ascii 50))) (audition-date uint) (compensation uint))
  (let
    (
      (audition-id (+ (var-get audition-counter) u1))
    )
    (asserts! (> (len project-name) u0) ERR-INVALID-STATUS)
    (asserts! (> compensation u0) ERR-INVALID-STATUS)
    (asserts! (> audition-date stacks-block-height) ERR-INVALID-STATUS)
    
    (map-set auditions
      { audition-id: audition-id }
      {
        casting-director: tx-sender,
        project-name: project-name,
        role-description: role-description,
        required-skills: required-skills,
        audition-date: audition-date,
        compensation: compensation,
        status: STATUS-ACTIVE,
        applications-count: u0
      }
    )
    
    (var-set audition-counter audition-id)
    (ok audition-id)
  )
)

;; Apply for audition
(define-public (apply-for-audition (audition-id uint) (talent-id uint) (notes (string-ascii 200)))
  (let
    (
      (audition (unwrap! (map-get? auditions { audition-id: audition-id }) ERR-AUDITION-NOT-FOUND))
      (talent (unwrap! (map-get? talent-profiles { talent-id: talent-id }) ERR-TALENT-NOT-FOUND))
    )
    (asserts! (is-eq (get actor talent) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status audition) STATUS-ACTIVE) ERR-INVALID-STATUS)
    (asserts! (is-none (map-get? audition-applications { audition-id: audition-id, talent-id: talent-id })) ERR-ALREADY-EXISTS)
    
    ;; Create application
    (map-set audition-applications
      { audition-id: audition-id, talent-id: talent-id }
      {
        application-date: stacks-block-height,
        status: STATUS-PENDING,
        notes: notes
      }
    )
    
    ;; Update applications count
    (map-set auditions
      { audition-id: audition-id }
      (merge audition { applications-count: (+ (get applications-count audition) u1) })
    )
    
    (ok true)
  )
)

;; Create booking
(define-public (create-booking (talent-id uint) (project-name (string-ascii 100)) (start-date uint) (end-date uint) (total-compensation uint))
  (let
    (
      (booking-id (+ (var-get booking-counter) u1))
      (talent (unwrap! (map-get? talent-profiles { talent-id: talent-id }) ERR-TALENT-NOT-FOUND))
    )
    (asserts! (> total-compensation u0) ERR-INVALID-STATUS)
    (asserts! (> start-date stacks-block-height) ERR-INVALID-STATUS)
    (asserts! (> end-date start-date) ERR-INVALID-STATUS)
    (asserts! (is-eq (get availability-status talent) STATUS-ACTIVE) ERR-UNAVAILABLE)
    
    (map-set bookings
      { booking-id: booking-id }
      {
        talent-id: talent-id,
        client: tx-sender,
        project-name: project-name,
        start-date: start-date,
        end-date: end-date,
        total-compensation: total-compensation,
        status: STATUS-PENDING,
        created-at: stacks-block-height
      }
    )
    
    (var-set booking-counter booking-id)
    (ok booking-id)
  )
)

;; Confirm booking (talent only)
(define-public (confirm-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? bookings { booking-id: booking-id }) ERR-BOOKING-NOT-FOUND))
      (talent (unwrap! (map-get? talent-profiles { talent-id: (get talent-id booking) }) ERR-TALENT-NOT-FOUND))
    )
    (asserts! (is-eq (get actor talent) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status booking) STATUS-PENDING) ERR-INVALID-STATUS)
    
    ;; Update booking status
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { status: STATUS-CONFIRMED })
    )
    
    ;; Update talent booking count
    (map-set talent-profiles
      { talent-id: (get talent-id booking) }
      (merge talent { total-bookings: (+ (get total-bookings talent) u1) })
    )
    
    (ok true)
  )
)

;; Update availability status
(define-public (update-availability (talent-id uint) (new-status uint))
  (let
    (
      (talent (unwrap! (map-get? talent-profiles { talent-id: talent-id }) ERR-TALENT-NOT-FOUND))
    )
    (asserts! (is-eq (get actor talent) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (or (is-eq new-status STATUS-ACTIVE) (is-eq new-status STATUS-INACTIVE)) ERR-INVALID-STATUS)
    
    (map-set talent-profiles
      { talent-id: talent-id }
      (merge talent { availability-status: new-status })
    )
    
    (ok true)
  )
)

;; Set availability for specific date
(define-public (set-date-availability (talent-id uint) (date uint) (available bool) (notes (string-ascii 100)))
  (let
    (
      (talent (unwrap! (map-get? talent-profiles { talent-id: talent-id }) ERR-TALENT-NOT-FOUND))
    )
    (asserts! (is-eq (get actor talent) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> date stacks-block-height) ERR-INVALID-STATUS)
    
    (map-set availability-calendar
      { talent-id: talent-id, date: date }
      {
        is-available: available,
        notes: notes
      }
    )
    
    (ok true)
  )
)

;; Update talent rating (admin only)
(define-public (update-talent-rating (talent-id uint) (new-rating uint))
  (let
    (
      (talent (unwrap! (map-get? talent-profiles { talent-id: talent-id }) ERR-TALENT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-rating u100) ERR-INVALID-STATUS)
    
    (map-set talent-profiles
      { talent-id: talent-id }
      (merge talent { rating: new-rating })
    )
    
    (ok true)
  )
)

;; Get talent profile
(define-read-only (get-talent-profile (talent-id uint))
  (map-get? talent-profiles { talent-id: talent-id })
)

;; Get audition details
(define-read-only (get-audition (audition-id uint))
  (map-get? auditions { audition-id: audition-id })
)

;; Get booking details
(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

;; Get audition application
(define-read-only (get-audition-application (audition-id uint) (talent-id uint))
  (map-get? audition-applications { audition-id: audition-id, talent-id: talent-id })
)

;; Get availability for specific date
(define-read-only (get-date-availability (talent-id uint) (date uint))
  (map-get? availability-calendar { talent-id: talent-id, date: date })
)

;; Get talent counter
(define-read-only (get-talent-count)
  (var-get talent-counter)
)

;; Get audition counter
(define-read-only (get-audition-count)
  (var-get audition-counter)
)

;; Get booking counter
(define-read-only (get-booking-count)
  (var-get booking-counter)
)
