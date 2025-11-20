;; ContentCreator DAO - Decentralized content creation and audience-driven curation platform
;; Creators earn tokens through content publication and community validation

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_ALREADY_CURATED (err u104))
(define-constant ERR_ALREADY_VOTED (err u105))
(define-constant ERR_SELF_PROMOTION (err u106))
(define-constant ERR_EMPTY_STRING (err u107))
(define-constant ERR_INVALID_SCORE (err u108))
(define-constant ERR_INVALID_CONTENT_ID (err u109))
(define-constant ERR_EMPTY_METADATA (err u110))

;; Constants
(define-constant MAX_SCORE u5)
(define-constant CURATION_REWARD u12)
(define-constant VIRAL_REWARD u25)
(define-constant FEATURED_REWARD u60)

;; Data maps
(define-map creators
  { creator-id: principal }
  { handle: (string-ascii 50), category: (string-ascii 20), followers: uint, tokens: uint, featured: bool }
)

(define-map published-content
  { content-id: uint }
  { 
    author: principal, 
    title: (string-ascii 500), 
    content-hash: (buff 32),
    timestamp: uint, 
    featured: bool,
    curation-count: uint,
    vote-count: uint,
    engagement-score: uint,
    score-count: uint
  }
)

(define-map content-curation
  { content-id: uint, curator: principal }
  { curated: bool }
)

(define-map audience-votes
  { content-id: uint, voter: principal }
  { vote-value: uint, vote-date: uint }
)

(define-map engagement-scores
  { content-id: uint, scorer: principal }
  { score: uint }
)

;; Variables
(define-data-var next-content-id uint u1)
(define-data-var action-counter uint u0)

;; Helper functions
(define-private (is-valid-content-id (content-id uint))
  (< content-id (var-get next-content-id))
)

;; Creator functions
(define-public (register-creator (handle (string-ascii 50)) (category (string-ascii 20)))
  (let ((caller tx-sender))
    (asserts! (> (len handle) u0) ERR_EMPTY_STRING)
    (asserts! (or (is-eq category "video") (is-eq category "music") (is-eq category "writing")) ERR_INVALID_INPUT)
    (asserts! (is-none (map-get? creators {creator-id: caller})) ERR_ALREADY_EXISTS)
    (ok (map-set creators 
      {creator-id: caller} 
      {handle: handle, category: category, followers: u0, tokens: u100, featured: false}))
  )
)

(define-public (update-creator (handle (string-ascii 50)) (category (string-ascii 20)))
  (let ((caller tx-sender))
    (asserts! (> (len handle) u0) ERR_EMPTY_STRING)
    (asserts! (or (is-eq category "video") (is-eq category "music") (is-eq category "writing")) ERR_INVALID_INPUT)
    (asserts! (is-some (map-get? creators {creator-id: caller})) ERR_NOT_FOUND)
    (ok (map-set creators 
      {creator-id: caller} 
      (merge (unwrap! (map-get? creators {creator-id: caller}) ERR_NOT_FOUND)
             {handle: handle, category: category})))
  )
)

;; Content functions
(define-public (publish-content (title (string-ascii 500)) (content-hash (buff 32)))
  (let ((caller tx-sender)
        (content-id (var-get next-content-id)))
    (asserts! (> (len title) u0) ERR_EMPTY_STRING)
    (asserts! (> (len content-hash) u0) ERR_EMPTY_METADATA)
    (asserts! (is-some (map-get? creators {creator-id: caller})) ERR_NOT_FOUND)
    (var-set action-counter (+ (var-get action-counter) u1))
    
    (map-set published-content 
      {content-id: content-id} 
      { 
        author: caller, 
        title: title, 
        content-hash: content-hash,
        timestamp: (var-get action-counter), 
        featured: false,
        curation-count: u0,
        vote-count: u0,
        engagement-score: u0,
        score-count: u0
      })
    (var-set next-content-id (+ content-id u1))
    (ok content-id)
  )
)

(define-public (curate-content (content-id uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-content-id content-id) ERR_INVALID_CONTENT_ID)
    (asserts! (is-some (map-get? creators {creator-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? published-content {content-id: content-id})) ERR_NOT_FOUND)
    
    (let ((content (unwrap! (map-get? published-content {content-id: content-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get author content))) ERR_SELF_PROMOTION)
      (asserts! (is-none (map-get? content-curation {content-id: content-id, curator: caller})) ERR_ALREADY_CURATED)
      
      (map-set content-curation 
        {content-id: content-id, curator: caller} 
        {curated: true})
      
      (let ((new-curation-count (+ (get curation-count content) u1))
            (content-author (unwrap! (map-get? creators {creator-id: (get author content)}) ERR_NOT_FOUND))
            (curator-creator (unwrap! (map-get? creators {creator-id: caller}) ERR_NOT_FOUND)))
        
        (map-set published-content 
          {content-id: content-id} 
          (merge content {
            curation-count: new-curation-count,
            featured: (>= new-curation-count u3)
          }))
        
        (map-set creators 
          {creator-id: caller} 
          (merge curator-creator {
            tokens: (+ (get tokens curator-creator) u5),
            followers: (+ (get followers curator-creator) u1)
          }))
        
        (if (and (>= new-curation-count u3) (not (get featured content)))
          (map-set creators 
            {creator-id: (get author content)} 
            (merge content-author {
              tokens: (+ (get tokens content-author) FEATURED_REWARD),
              followers: (+ (get followers content-author) u10),
              featured: true
            }))
          true)
        
        (ok new-curation-count)
      )
    )
  )
)

(define-public (vote-on-content (content-id uint) (vote-value uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-content-id content-id) ERR_INVALID_CONTENT_ID)
    (asserts! (> vote-value u0) ERR_INVALID_INPUT)
    (asserts! (is-some (map-get? creators {creator-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? published-content {content-id: content-id})) ERR_NOT_FOUND)
    
    (let ((content (unwrap! (map-get? published-content {content-id: content-id}) ERR_NOT_FOUND)))
      (asserts! (get featured content) ERR_UNAUTHORIZED)
      
      (map-set audience-votes 
        {content-id: content-id, voter: caller} 
        {vote-value: vote-value, vote-date: (var-get action-counter)})
      
      (let ((new-vote-count (+ (get vote-count content) vote-value))
            (content-author (unwrap! (map-get? creators {creator-id: (get author content)}) ERR_NOT_FOUND)))
        
        (map-set published-content 
          {content-id: content-id} 
          (merge content {vote-count: new-vote-count}))
        
        (map-set creators 
          {creator-id: (get author content)} 
          (merge content-author {
            tokens: (+ (get tokens content-author) (* CURATION_REWARD vote-value))
          }))
        
        (ok new-vote-count)
      )
    )
  )
)

(define-public (score-engagement (content-id uint) (score uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-content-id content-id) ERR_INVALID_CONTENT_ID)
    (asserts! (and (>= score u1) (<= score MAX_SCORE)) ERR_INVALID_SCORE)
    (asserts! (is-some (map-get? creators {creator-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? published-content {content-id: content-id})) ERR_NOT_FOUND)
    
    (let ((content (unwrap! (map-get? published-content {content-id: content-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get author content))) ERR_SELF_PROMOTION)
      (asserts! (is-none (map-get? engagement-scores {content-id: content-id, scorer: caller})) ERR_ALREADY_VOTED)
      
      (map-set engagement-scores 
        {content-id: content-id, scorer: caller} 
        {score: score})
      
      (let ((current-total-score (* (get engagement-score content) (get score-count content)))
            (new-score-count (+ (get score-count content) u1))
            (new-total-score (+ current-total-score score))
            (new-average-score (/ new-total-score new-score-count))
            (content-author (unwrap! (map-get? creators {creator-id: (get author content)}) ERR_NOT_FOUND))
            (scorer-creator (unwrap! (map-get? creators {creator-id: caller}) ERR_NOT_FOUND)))
        
        (map-set published-content 
          {content-id: content-id} 
          (merge content {
            engagement-score: new-average-score,
            score-count: new-score-count
          }))
        
        (map-set creators 
          {creator-id: caller} 
          (merge scorer-creator {
            tokens: (+ (get tokens scorer-creator) u2),
            followers: (+ (get followers scorer-creator) u1)
          }))
        
        (if (>= score u4)
          (map-set creators 
            {creator-id: (get author content)} 
            (merge content-author {
              tokens: (+ (get tokens content-author) VIRAL_REWARD),
              followers: (+ (get followers content-author) u5)
            }))
          true)
        
        (ok new-average-score)
      )
    )
  )
)

;; Read-only functions
(define-read-only (get-creator-profile (creator-id principal))
  (map-get? creators {creator-id: creator-id})
)

(define-read-only (get-content (content-id uint))
  (map-get? published-content {content-id: content-id})
)

(define-read-only (get-content-curation (content-id uint) (curator principal))
  (map-get? content-curation {content-id: content-id, curator: curator})
)

(define-read-only (get-audience-vote (content-id uint) (voter principal))
  (map-get? audience-votes {content-id: content-id, voter: voter})
)

(define-read-only (get-engagement-score (content-id uint) (scorer principal))
  (map-get? engagement-scores {content-id: content-id, scorer: scorer})
)

(define-read-only (get-total-content)
  (- (var-get next-content-id) u1)
)