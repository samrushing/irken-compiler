;; -*- Mode: Irken -*-

;; a small HTTP/1.1 server (rfc9112), for clients that don't speak h2.
;;
;; each request reaches <handler> as the same object doom/http/h2.scm
;;  makes (send-headers, send-data, send-with-generator, recv-body,
;;  headers, get-info ...), so a handler written for h2 serves HTTP/1.1
;;  unchanged:
;;
;;  - the headers are an h2-style list: :method, :scheme ("https"),
;;    :authority (from Host), :path, then the rest, names lowercased.
;;  - a response with data is sent chunked, unless the handler gives a
;;    content-length; without data, it gets "content-length: 0".  HEAD
;;    gets the headers only.
;;
;; limits: one request at a time (a pipelined request waits its turn),
;;  headers up to 16KB, a request body only with Content-Length (no
;;  chunked uploads) and up to 64KB.  anything else gets an error
;;  status and the connection is closed.

(require "lib/time.scm")

(define h1-max-head 16384)
(define h1-max-body 65536)

(define h1-reason
  "100" -> "Continue"
  "200" -> "OK"
  "204" -> "No Content"
  "206" -> "Partial Content"
  "301" -> "Moved Permanently"
  "302" -> "Found"
  "303" -> "See Other"
  "304" -> "Not Modified"
  "307" -> "Temporary Redirect"
  "308" -> "Permanent Redirect"
  "400" -> "Bad Request"
  "401" -> "Unauthorized"
  "403" -> "Forbidden"
  "404" -> "Not Found"
  "405" -> "Method Not Allowed"
  "411" -> "Length Required"
  "413" -> "Content Too Large"
  "421" -> "Misdirected Request"
  "429" -> "Too Many Requests"
  "431" -> "Request Header Fields Too Large"
  "500" -> "Internal Server Error"
  "501" -> "Not Implemented"
  "503" -> "Service Unavailable"
  "505" -> "HTTP Version Not Supported"
  _     -> "")

;; a header name or value must not end the line early.
(define (h1-clean s)
  (if (or (>= (string-find "\r" s) 0) (>= (string-find "\n" s) 0))
      (raise (:H1/BadHeader s))
      s))

(define (h1-lookup name headers)
  (match headers with
    () -> (maybe:no)
    ((:tuple k v) . tl) -> (if (string=? k name) (maybe:yes v) (h1-lookup name tl))))

(define (h1-has? name headers)
  (match (h1-lookup name headers) with
    (maybe:yes _) -> #t
    (maybe:no)    -> #f))

;; "1234" -> (maybe 1234): digits only.
(define (h1-parse-length s)
  (if (and (> (string-length s) 0)
           (< (string-length s) 16)
           (every? digit? (string->list s)))
      (maybe:yes (string->int s))
      (maybe:no)))

(define (h1-token-char? ch)
  (or (letter? ch) (digit? ch) (char=? ch #\-) (char=? ch #\_)))

;; <conn> is a doom socket (e.g. from tls13/make-channel).  returns a
;;  thunk that serves requests until the client closes (raising
;;  Doom/EOF, as h2.scm's does) or we decide to stop.  closing <conn> is
;;  up to the caller.
(define (make-h1-conn addr conn handler)

  (let ((pending "")        ;; bytes received but not yet used
        (nrequests 0))

    ;; read until <pending> holds a complete head (up to CRLFCRLF).
    ;;  -> (maybe head), (maybe:no) if it's too big.
    (define (read-head)
      (let loop ()
        (let ((end (string-find "\r\n\r\n" pending)))
          (cond ((>= end 0)
                 (let ((head (substring pending 0 end)))
                   (set! pending (substring pending (+ end 4) (string-length pending)))
                   (maybe:yes head)))
                ((> (string-length pending) h1-max-head) (maybe:no))
                (else
                 (set! pending (string-append pending (conn.recv)))
                 (loop))))))

    (define (read-body n)
      (while (< (string-length pending) n)
        (set! pending (string-append pending (conn.recv))))
      (let ((body (substring pending 0 n)))
        (set! pending (substring pending n (string-length pending)))
        body))

    ;; a response we make ourselves (not the handler's), before closing.
    (define (send-error status)
      (let ((body (format status " " (h1-reason status) "\n")))
        (conn.send (format "HTTP/1.1 " status " " (h1-reason status) "\r\n"
                           "content-type: text/plain\r\n"
                           "content-length: " (int (string-length body)) "\r\n"
                           "connection: close\r\n"
                           "\r\n"
                           body))))

    ;; "Name: value" lines -> (list (:tuple name value)), or raise.
    (define (parse-fields lines)
      (map (lambda (line)
             (let ((colon (string-find ":" line)))
               (when (<= colon 0)
                 (raise (:H1/BadRequest "header line")))
               (let ((name (downcase (substring line 0 colon))))
                 (when (not (every? h1-token-char? (string->list name)))
                   (raise (:H1/BadRequest "header name")))
                 (:tuple name (string-trim-both (substring line (+ colon 1) (string-length line)))))))
           lines))

    (define (expects-continue? fields)
      (match (h1-lookup "expect" fields) with
        (maybe:yes v) -> (string=? (downcase v) "100-continue")
        (maybe:no)    -> #f))

    ;; one request -> #t to keep the connection open.
    (define (serve-one head)
      (let ((lines (string-split-string head "\r\n")))
        (match (string-split (first lines) #\space) with
          (method target version)
          -> (let ((fields (parse-fields (rest lines)))
                   (http10? (string=? version "HTTP/1.0")))
               (cond ((not (or http10? (string=? version "HTTP/1.1")))
                      (send-error "505") #f)
                     ((not (starts-with target "/"))
                      (send-error "400") #f)
                     ((h1-has? "transfer-encoding" fields)
                      (send-error "501") #f)
                     (else
                      (let ((close? (match (h1-lookup "connection" fields) with
                                      (maybe:yes v) -> (or (string=? (downcase v) "close") http10?)
                                      (maybe:no) -> http10?))
                            (clen (match (h1-lookup "content-length" fields) with
                                    (maybe:yes v) -> (h1-parse-length v)
                                    (maybe:no) -> (maybe:yes 0))))
                        (match clen with
                          (maybe:no) -> (begin (send-error "400") #f)
                          (maybe:yes n)
                          -> (cond ((> n h1-max-body) (send-error "413") #f)
                                   (else
                                    (when (and (> n 0) (expects-continue? fields))
                                      (conn.send "HTTP/1.1 100 Continue\r\n\r\n"))
                                    (respond method target fields (read-body n) close? http10?))))))))
          _ -> (begin (send-error "400") #f))))

    (define (respond method target fields body close0? http10?)
      (inc! nrequests)
      (let ((authority (match (h1-lookup "host" fields) with (maybe:yes h) -> h (maybe:no) -> ""))
            (headers (append (list (:tuple ":method" method)
                                   (:tuple ":scheme" "https")
                                   (:tuple ":authority" authority)
                                   (:tuple ":path" target))
                             (filter (lambda (f) (match f with (:tuple k _) -> (not (string=? k "host")))) fields)))
            (head? (string=? method "HEAD"))
            (close? close0?)
            (status "000")
            (bytes-sent 0)
            (start-time (timespec->nanoseconds (gettime/monotonic)))
            (headers-sent #f)
            (chunked #f)       ;; the body goes in chunks
            (done #f))

        (define (send-headers stat oheaders has-data?)
          (assert (not headers-sent))
          (set! status stat)
          (set! headers-sent #t)
          (let ((no-body? (or (string=? stat "304") (string=? stat "204") (starts-with stat "1")))
                (lines (list:nil)))
            (for-list h oheaders
              (match h with
                (:tuple name val)
                -> (push! lines (format (h1-clean name) ": " (h1-clean val) "\r\n"))))
            (cond ((or no-body? (h1-has? "content-length" oheaders)) #u)
                  ((not has-data?) (push! lines "content-length: 0\r\n"))
                  ;; HTTP/1.0 has no chunks: the body ends when we close.
                  (http10? (set! close? #t))
                  (else (set! chunked #t) (push! lines "transfer-encoding: chunked\r\n")))
            (when close?
              (push! lines "connection: close\r\n"))
            (conn.send (format "HTTP/1.1 " stat " " (h1-reason stat) "\r\n"
                               (string-concat (reverse lines))
                               "\r\n"))
            (when (or (not has-data?) no-body?)
              (set! done #t))))

        (define (send-data data last?)
          (assert (not done))
          (when (and (not head?) (> (string-length data) 0))
            (if chunked
                (conn.send (format (hex (string-length data)) "\r\n" data "\r\n"))
                (conn.send data)))
          (inc! bytes-sent (string-length data))
          (when last?
            (when (and chunked (not head?))
              (conn.send "0\r\n\r\n"))
            (set! done #t)))

        (define (send-with-generator gen)
          (for (last? chunk) (notify-last-gen gen)
            (send-data chunk last?)))

        (define (recv-body) body)

        (define (get-info)
          {addr    = addr
           bytes   = bytes-sent
           elapsed = (- (timespec->nanoseconds (gettime/monotonic)) start-time)
           status  = status
           sid     = nrequests})

        (handler {send-headers        = send-headers
                  send-data           = send-data
                  send-with-generator = send-with-generator
                  recv-body           = recv-body
                  stream-id           = nrequests
                  headers             = headers
                  get-info            = get-info
                  get-conn            = (lambda () conn)})
        ;; a handler that didn't finish its response: finish it; one that
        ;;  never started a response gets a 500.
        (cond ((not headers-sent) (send-error "500") #f)
              ((not done) (send-data "" #t) (not close?))
              (else (not close?)))))

    (lambda ()
      (let loop ()
        (match (read-head) with
          (maybe:no) -> (send-error "431")
          (maybe:yes head)
          -> (when (try
                    (serve-one head)
                    except
                    (:H1/BadRequest _) -> (begin (send-error "400") #f))
               (loop)))))))
