;; Biosystematic-Chain-Authority-Protocol
;; Supports collaborative botanical research initiatives while ensuring immutable specimen provenance

;; ===============================
;; ERROR CODE DEFINITIONS
;; ===============================

;; System operational error constants
(define-constant ERR_INVALID_CURATOR_PRIVILEGES (err u700))
(define-constant ERR_SPECIMEN_NOT_FOUND (err u701))
(define-constant ERR_DUPLICATE_SPECIMEN_RECORD (err u702))
(define-constant ERR_INVALID_BOTANICAL_NAME (err u703))
(define-constant ERR_MEASUREMENT_OUT_OF_RANGE (err u704))
(define-constant ERR_ACCESS_CONTROL_VIOLATION (err u705))

;; Administrative control constants
(define-constant CONTRACT_ADMINISTRATOR tx-sender)

;; Global specimen counter for sequential identification
(define-data-var global-specimen-counter uint u0)

;; ===============================
;; PRIMARY DATA STORAGE STRUCTURES
;; ===============================

;; Core botanical specimen registry mapping
(define-map botanical-specimen-registry
  { specimen-id: uint }
  {
    scientific-designation: (string-ascii 80),
    specimen-guardian: principal,
    dimensional-measurement: uint,
    registration-block: uint,
    research-notes: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research collaboration access control matrix
(define-map researcher-access-permissions
  { specimen-id: uint, researcher-principal: principal }
  { data-access-granted: bool }
)

;; ===============================
;; INTERNAL VERIFICATION FUNCTIONS
;; ===============================

;; Verifies existence of specimen record in registry
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-specimen-registry { specimen-id: specimen-id }))
)

;; Validates genetic marker data according to molecular standards
(define-private (validate-genetic-markers (marker-list (list 8 (string-ascii 40))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u8)
    (is-eq (len (filter validate-single-marker marker-list)) (len marker-list))
  )
)

;; Confirms specimen guardian authorization for modifications
(define-private (verify-specimen-guardian (specimen-id uint) (guardian-principal principal))
  (match (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    specimen-data (is-eq (get specimen-guardian specimen-data) guardian-principal)
    false
  )
)

;; Retrieves dimensional measurement value from specimen record
(define-private (get-specimen-measurement (specimen-id uint))
  (default-to u0 
    (get dimensional-measurement 
      (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    )
  )
)

;; Validates individual genetic marker format compliance
(define-private (validate-single-marker (genetic-marker (string-ascii 40)))
  (and 
    (> (len genetic-marker) u0)
    (< (len genetic-marker) u41)
  )
)

;; ===============================
;; SPECIMEN MANAGEMENT OPERATIONS
;; ===============================

;; Registers new botanical specimen with complete metadata
(define-public (register-botanical-specimen 
  (scientific-name (string-ascii 80)) 
  (specimen-dimensions uint) 
  (research-annotation (string-ascii 256)) 
  (molecular-markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get global-specimen-counter) u1))
    )
    ;; Validate scientific nomenclature parameters
    (asserts! (> (len scientific-name) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_BOTANICAL_NAME)
    ;; Validate dimensional measurement boundaries
    (asserts! (> specimen-dimensions u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< specimen-dimensions u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Validate research annotation content
    (asserts! (> (len research-annotation) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len research-annotation) u257) ERR_INVALID_BOTANICAL_NAME)
    ;; Validate molecular marker data integrity
    (asserts! (validate-genetic-markers molecular-markers) ERR_INVALID_BOTANICAL_NAME)

    ;; Insert specimen record into blockchain registry
    (map-insert botanical-specimen-registry
      { specimen-id: new-specimen-id }
      {
        scientific-designation: scientific-name,
        specimen-guardian: tx-sender,
        dimensional-measurement: specimen-dimensions,
        registration-block: block-height,
        research-notes: research-annotation,
        genetic-identifiers: molecular-markers
      }
    )

    ;; Initialize guardian access permissions
    (map-insert researcher-access-permissions
      { specimen-id: new-specimen-id, researcher-principal: tx-sender }
      { data-access-granted: true }
    )

    ;; Update global specimen counter
    (var-set global-specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen registration function with reorganized validation
(define-public (catalog-plant-specimen 
  (botanical-nomenclature (string-ascii 80)) 
  (morphological-data uint) 
  (taxonomic-description (string-ascii 256)) 
  (dna-sequences (list 8 (string-ascii 40))))
  (let
    (
      (specimen-identifier (+ (var-get global-specimen-counter) u1))
    )
    ;; Scientific name validation protocol
    (asserts! (> (len botanical-nomenclature) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len botanical-nomenclature) u81) ERR_INVALID_BOTANICAL_NAME)
    ;; Morphological measurement validation
    (asserts! (> morphological-data u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< morphological-data u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Taxonomic description validation
    (asserts! (> (len taxonomic-description) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len taxonomic-description) u257) ERR_INVALID_BOTANICAL_NAME)
    ;; DNA sequence validation protocol
    (asserts! (validate-genetic-markers dna-sequences) ERR_INVALID_BOTANICAL_NAME)

    ;; Commit specimen data to distributed ledger
    (map-insert botanical-specimen-registry
      { specimen-id: specimen-identifier }
      {
        scientific-designation: botanical-nomenclature,
        specimen-guardian: tx-sender,
        dimensional-measurement: morphological-data,
        registration-block: block-height,
        research-notes: taxonomic-description,
        genetic-identifiers: dna-sequences
      }
    )

    ;; Establish initial data access rights
    (map-insert researcher-access-permissions
      { specimen-id: specimen-identifier, researcher-principal: tx-sender }
      { data-access-granted: true }
    )

    ;; Increment specimen sequence counter
    (var-set global-specimen-counter specimen-identifier)
    (ok specimen-identifier)
  )
)

;; Updates existing specimen record with revised scientific data
(define-public (modify-specimen-metadata 
  (target-specimen-id uint) 
  (updated-scientific-name (string-ascii 80)) 
  (updated-dimensions uint) 
  (updated-notes (string-ascii 256)) 
  (updated-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen existence and guardian authorization
    (asserts! (specimen-record-exists target-specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-guardian current-specimen-data) tx-sender) ERR_ACCESS_CONTROL_VIOLATION)

    ;; Validate updated scientific nomenclature
    (asserts! (> (len updated-scientific-name) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len updated-scientific-name) u81) ERR_INVALID_BOTANICAL_NAME)
    ;; Validate updated dimensional parameters
    (asserts! (> updated-dimensions u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< updated-dimensions u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Validate updated research notes
    (asserts! (> (len updated-notes) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len updated-notes) u257) ERR_INVALID_BOTANICAL_NAME)
    ;; Validate updated genetic markers
    (asserts! (validate-genetic-markers updated-markers) ERR_INVALID_BOTANICAL_NAME)

    ;; Apply modifications to specimen record
    (map-set botanical-specimen-registry
      { specimen-id: target-specimen-id }
      (merge current-specimen-data { 
        scientific-designation: updated-scientific-name, 
        dimensional-measurement: updated-dimensions, 
        research-notes: updated-notes, 
        genetic-identifiers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen record from botanical registry
(define-public (remove-specimen-record (target-specimen-id uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and user has removal authority
    (asserts! (specimen-record-exists target-specimen-id) ERR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-guardian specimen-data) tx-sender) ERR_ACCESS_CONTROL_VIOLATION)

    ;; Execute permanent specimen record deletion
    (map-delete botanical-specimen-registry { specimen-id: target-specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA VISUALIZATION AND QUERY FUNCTIONS
;; ===============================

;; Generates comprehensive specimen data visualization
(define-public (create-specimen-visualization (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Construct visualization data package for user interface
    (ok {
      display-section: "Botanical Specimen Visualization Interface",
      scientific-designation: (get scientific-designation specimen-record),
      specimen-guardian: (get specimen-guardian specimen-record),
      research-notes: (get research-notes specimen-record),
      genetic-identifiers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Retrieves essential specimen information with optimized performance
(define-public (fetch-specimen-essentials (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen data with minimal computational overhead
    (ok {
      scientific-designation: (get scientific-designation specimen-record),
      specimen-guardian: (get specimen-guardian specimen-record),
      dimensional-measurement: (get dimensional-measurement specimen-record)
    })
  )
)

;; Constructs detailed specimen information package
(define-public (assemble-specimen-details (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Generate comprehensive specimen data structure
    (ok {
      scientific-name: (get scientific-designation specimen-record),
      guardian: (get specimen-guardian specimen-record),
      dimensions: (get dimensional-measurement specimen-record),
      notes: (get research-notes specimen-record),
      markers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Provides minimal specimen identification for citation purposes
(define-public (get-specimen-citation-data (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return citation-ready minimal specimen information
    (ok {
      scientific-designation: (get scientific-designation specimen-record),
      specimen-guardian: (get specimen-guardian specimen-record)
    })
  )
)

;; Extracts research notes field from specimen record
(define-public (retrieve-research-annotation (target-specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: target-specimen-id }) ERR_SPECIMEN_NOT_FOUND))
    )
    (ok (get research-notes specimen-record))
  )
)

;; ===============================
;; VALIDATION AND UTILITY OPERATIONS
;; ===============================

;; Validates specimen registration parameters before submission
(define-public (verify-registration-parameters 
  (scientific-name (string-ascii 80)) 
  (dimensions uint) 
  (notes (string-ascii 256)) 
  (markers (list 8 (string-ascii 40))))
  (begin
    ;; Verify scientific nomenclature compliance with botanical standards
    (asserts! (> (len scientific-name) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len scientific-name) u81) ERR_INVALID_BOTANICAL_NAME)
    ;; Verify dimensional measurements within acceptable scientific range
    (asserts! (> dimensions u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< dimensions u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Verify research notes meet documentation requirements
    (asserts! (> (len notes) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len notes) u257) ERR_INVALID_BOTANICAL_NAME)
    ;; Verify genetic markers conform to molecular identification standards
    (asserts! (validate-genetic-markers markers) ERR_INVALID_BOTANICAL_NAME)
    (ok true)
  )
)

;; Additional specimen data validation with alternative parameter structure
(define-public (confirm-specimen-data-integrity 
  (botanical-name (string-ascii 80)) 
  (measurement-value uint) 
  (descriptive-text (string-ascii 256)) 
  (molecular-data (list 8 (string-ascii 40))))
  (begin
    ;; Botanical nomenclature verification protocol
    (asserts! (> (len botanical-name) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len botanical-name) u81) ERR_INVALID_BOTANICAL_NAME)
    ;; Measurement value boundary verification
    (asserts! (> measurement-value u0) ERR_MEASUREMENT_OUT_OF_RANGE)
    (asserts! (< measurement-value u2000000000) ERR_MEASUREMENT_OUT_OF_RANGE)
    ;; Descriptive text content verification
    (asserts! (> (len descriptive-text) u0) ERR_INVALID_BOTANICAL_NAME)
    (asserts! (< (len descriptive-text) u257) ERR_INVALID_BOTANICAL_NAME)
    ;; Molecular data format verification
    (asserts! (validate-genetic-markers molecular-data) ERR_INVALID_BOTANICAL_NAME)
    (ok true)
  )
)

;; Retrieves current global specimen counter value
(define-public (get-total-specimen-count)
  (ok (var-get global-specimen-counter))
)

;; Advanced specimen data extraction with multiple field selection
(define-public (extract-specimen-metadata-subset (specimen-identifier uint))
  (let
    (
      (specimen-data (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-identifier }) ERR_SPECIMEN_NOT_FOUND))
    )
    ;; Return selected metadata fields for specialized analysis
    (ok {
      registration-block: (get registration-block specimen-data),
      dimensional-measurement: (get dimensional-measurement specimen-data),
      genetic-identifiers: (get genetic-identifiers specimen-data)
    })
  )
)

