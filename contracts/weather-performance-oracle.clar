;; Weather Performance Oracle Smart Contract
;; Handles external weather data integration and validation for renewable energy insurance
;; Monitors solar irradiance, wind speed, and extreme weather events

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-DATA (err u101))
(define-constant ERR-STATION-EXISTS (err u102))
(define-constant ERR-STATION-NOT-FOUND (err u103))
(define-constant ERR-INVALID-THRESHOLD (err u104))
(define-constant ERR-EXTREME-WEATHER-ACTIVE (err u105))

;; Data Variables
(define-data-var next-station-id uint u1)
(define-data-var oracle-update-fee uint u1000000) ;; 1 STX in microSTX
(define-data-var max-data-age uint u3600) ;; 1 hour in seconds

;; Data Maps
(define-map weather-stations 
    { station-id: uint }
    {
        location: (string-ascii 100),
        latitude: int,
        longitude: int,
        operator: principal,
        active: bool,
        installation-type: (string-ascii 20), ;; "solar" or "wind"
        created-at: uint
    }
)

(define-map weather-data
    { station-id: uint, timestamp: uint }
    {
        solar-irradiance: uint, ;; W/m2 (0-1500 range)
        wind-speed: uint, ;; m/s * 100 (for decimal precision)
        temperature: int, ;; Celsius * 100
        humidity: uint, ;; percentage
        pressure: uint, ;; hPa * 100
        precipitation: uint, ;; mm * 100
        data-source: (string-ascii 50),
        validated: bool
    }
)

(define-map extreme-weather-events
    { event-id: uint }
    {
        station-id: uint,
        event-type: (string-ascii 20), ;; "hurricane", "hail", "tornado", "extreme-temp"
        severity: uint, ;; 1-5 scale
        start-time: uint,
        end-time: (optional uint),
        impact-radius: uint, ;; meters
        verified: bool
    }
)

(define-map performance-thresholds
    { station-id: uint }
    {
        min-solar-irradiance: uint, ;; minimum W/m2 for insurance trigger
        max-wind-speed: uint, ;; maximum m/s * 100 for safety
        min-wind-speed: uint, ;; minimum m/s * 100 for generation
        extreme-temp-high: int, ;; Celsius * 100
        extreme-temp-low: int, ;; Celsius * 100
        max-precipitation: uint ;; mm * 100 per hour
    }
)

(define-map authorized-oracles principal bool)

;; Authorization Functions
(define-public (add-authorized-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (ok (map-set authorized-oracles oracle true))
    )
)

(define-public (remove-authorized-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (ok (map-delete authorized-oracles oracle))
    )
)

(define-read-only (is-authorized-oracle (oracle principal))
    (default-to false (map-get? authorized-oracles oracle))
)

;; Weather Station Management
(define-public (register-weather-station 
    (location (string-ascii 100))
    (latitude int)
    (longitude int)
    (installation-type (string-ascii 20))
)
    (let (
        (station-id (var-get next-station-id))
    )
        (asserts! (or (is-eq installation-type "solar") (is-eq installation-type "wind")) ERR-INVALID-DATA)
        (asserts! (is-none (map-get? weather-stations { station-id: station-id })) ERR-STATION-EXISTS)
        
        (map-set weather-stations
            { station-id: station-id }
            {
                location: location,
                latitude: latitude,
                longitude: longitude,
                operator: tx-sender,
                active: true,
                installation-type: installation-type,
                created-at: stacks-block-height
            }
        )
        
        (var-set next-station-id (+ station-id u1))
        (ok station-id)
    )
)

(define-public (update-station-status (station-id uint) (active bool))
    (let (
        (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR-STATION-NOT-FOUND))
    )
        (asserts! (or (is-eq tx-sender (get operator station)) (is-eq tx-sender CONTRACT-OWNER)) ERR-UNAUTHORIZED)
        
        (map-set weather-stations
            { station-id: station-id }
            (merge station { active: active })
        )
        (ok true)
    )
)

;; Weather Data Submission
(define-public (submit-weather-data
    (station-id uint)
    (timestamp uint)
    (solar-irradiance uint)
    (wind-speed uint)
    (temperature int)
    (humidity uint)
    (pressure uint)
    (precipitation uint)
    (data-source (string-ascii 50))
)
    (let (
        (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR-STATION-NOT-FOUND))
    )
        (asserts! (is-authorized-oracle tx-sender) ERR-UNAUTHORIZED)
        (asserts! (get active station) ERR-INVALID-DATA)
        (asserts! (<= solar-irradiance u1500) ERR-INVALID-DATA)
        (asserts! (<= wind-speed u10000) ERR-INVALID-DATA)
        (asserts! (<= humidity u100) ERR-INVALID-DATA)
        
        (map-set weather-data
            { station-id: station-id, timestamp: timestamp }
            {
                solar-irradiance: solar-irradiance,
                wind-speed: wind-speed,
                temperature: temperature,
                humidity: humidity,
                pressure: pressure,
                precipitation: precipitation,
                data-source: data-source,
                validated: false
            }
        )
        (ok true)
    )
)

;; Data Validation
(define-public (validate-weather-data (station-id uint) (timestamp uint))
    (let (
        (data (unwrap! (map-get? weather-data { station-id: station-id, timestamp: timestamp }) ERR-INVALID-DATA))
    )
        (asserts! (is-authorized-oracle tx-sender) ERR-UNAUTHORIZED)
        
        (map-set weather-data
            { station-id: station-id, timestamp: timestamp }
            (merge data { validated: true })
        )
        (ok true)
    )
)

;; Performance Threshold Management
(define-public (set-performance-thresholds
    (station-id uint)
    (min-solar-irradiance uint)
    (max-wind-speed uint)
    (min-wind-speed uint)
    (extreme-temp-high int)
    (extreme-temp-low int)
    (max-precipitation uint)
)
    (let (
        (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR-STATION-NOT-FOUND))
    )
        (asserts! (or (is-eq tx-sender (get operator station)) (is-eq tx-sender CONTRACT-OWNER)) ERR-UNAUTHORIZED)
        (asserts! (< min-wind-speed max-wind-speed) ERR-INVALID-THRESHOLD)
        (asserts! (< extreme-temp-low extreme-temp-high) ERR-INVALID-THRESHOLD)
        
        (map-set performance-thresholds
            { station-id: station-id }
            {
                min-solar-irradiance: min-solar-irradiance,
                max-wind-speed: max-wind-speed,
                min-wind-speed: min-wind-speed,
                extreme-temp-high: extreme-temp-high,
                extreme-temp-low: extreme-temp-low,
                max-precipitation: max-precipitation
            }
        )
        (ok true)
    )
)

;; Extreme Weather Event Reporting
(define-public (report-extreme-weather
    (station-id uint)
    (event-type (string-ascii 20))
    (severity uint)
    (start-time uint)
    (impact-radius uint)
)
    (let (
        (event-id (var-get next-station-id)) ;; Reusing counter for simplicity
        (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR-STATION-NOT-FOUND))
    )
        (asserts! (is-authorized-oracle tx-sender) ERR-UNAUTHORIZED)
        (asserts! (<= severity u5) ERR-INVALID-DATA)
        (asserts! (get active station) ERR-INVALID-DATA)
        
        (map-set extreme-weather-events
            { event-id: event-id }
            {
                station-id: station-id,
                event-type: event-type,
                severity: severity,
                start-time: start-time,
                end-time: none,
                impact-radius: impact-radius,
                verified: false
            }
        )
        (ok event-id)
    )
)

(define-public (end-extreme-weather-event (event-id uint) (end-time uint))
    (let (
        (event (unwrap! (map-get? extreme-weather-events { event-id: event-id }) ERR-INVALID-DATA))
    )
        (asserts! (is-authorized-oracle tx-sender) ERR-UNAUTHORIZED)
        (asserts! (>= end-time (get start-time event)) ERR-INVALID-DATA)
        
        (map-set extreme-weather-events
            { event-id: event-id }
            (merge event { end-time: (some end-time) })
        )
        (ok true)
    )
)

;; Read Functions
(define-read-only (get-weather-station (station-id uint))
    (map-get? weather-stations { station-id: station-id })
)

(define-read-only (get-weather-data (station-id uint) (timestamp uint))
    (map-get? weather-data { station-id: station-id, timestamp: timestamp })
)

(define-read-only (get-performance-thresholds (station-id uint))
    (map-get? performance-thresholds { station-id: station-id })
)

(define-read-only (get-extreme-weather-event (event-id uint))
    (map-get? extreme-weather-events { event-id: event-id })
)

(define-read-only (check-threshold-breach 
    (station-id uint) 
    (timestamp uint)
)
    (let (
        (data (unwrap! (map-get? weather-data { station-id: station-id, timestamp: timestamp }) (err "no-data")))
        (thresholds (unwrap! (map-get? performance-thresholds { station-id: station-id }) (err "no-thresholds")))
        (station (unwrap! (map-get? weather-stations { station-id: station-id }) (err "no-station")))
    )
        (ok {
            solar-below-threshold: (and 
                (is-eq (get installation-type station) "solar")
                (< (get solar-irradiance data) (get min-solar-irradiance thresholds))
            ),
            wind-above-max: (and
                (is-eq (get installation-type station) "wind")
                (> (get wind-speed data) (get max-wind-speed thresholds))
            ),
            wind-below-min: (and
                (is-eq (get installation-type station) "wind")
                (< (get wind-speed data) (get min-wind-speed thresholds))
            ),
            extreme-temp: (or
                (> (get temperature data) (get extreme-temp-high thresholds))
                (< (get temperature data) (get extreme-temp-low thresholds))
            ),
            excessive-precipitation: (> (get precipitation data) (get max-precipitation thresholds))
        })
    )
)

;; Utility Functions
(define-read-only (get-contract-info)
    {
        next-station-id: (var-get next-station-id),
        oracle-fee: (var-get oracle-update-fee),
        max-data-age: (var-get max-data-age),
        contract-owner: CONTRACT-OWNER
    }
)

;; title: weather-performance-oracle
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

