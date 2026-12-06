;; -*- Mode: Irken -*-

;; doom/http/h1server.scm, through a fake connection: requests come
;;  from a script, and what the server sends is printed (with each CRLF
;;  shown as "|", and a bare newline as "~").

(require "lib/basis.scm")
(require "doom/http/h1server.scm")

(define (run input)
  (let ((parts input)
        (out (list:nil)))
    (define (recv)
      (match parts with
        () -> (raise (:Doom/EOF 0))
        (hd . tl) -> (begin (set! parts tl) hd)))
    (define (send s) (push! out s))
    (let ((conn {recv=recv send=send}))
      (define (handler req)
        (match (h1-lookup ":path" req.headers) with
          (maybe:yes "/hello")
          -> (begin
               (req.send-headers "200" (list (:tuple "content-type" "text/plain")) #t)
               (req.send-with-generator (list-generator (list "hello, " (match (h1-lookup ":authority" req.headers) with
                                                                         (maybe:yes a) -> a
                                                                         (maybe:no) -> "?")))))
          (maybe:yes "/echo")
          -> (let ((body (req.recv-body)))
               (req.send-headers "200" (list (:tuple "content-length" (int->string (string-length body)))) #t)
               (req.send-data body #t))
          (maybe:yes "/empty")
          -> (req.send-headers "304" (list (:tuple "etag" "\"x\"")) #f)
          (maybe:yes "/nothing")
          -> #u
          _ -> (req.send-headers "404" (list:nil) #f)))
      (try
       ((make-h1-conn "test" conn handler))
       except
       (:Doom/EOF _) -> #u)
      (let ((crlf (string-join (string-split-string (string-concat (reverse out)) "\r\n") "|")))
        (printf (string-join (string-split crlf #\newline) "~") "\n")))))

;; keep-alive, chunked; Host becomes :authority
(run (list "GET /hello HTTP/1.1\r\nHost: example.com\r\n\r\nGET /nope HTTP/1.1\r\nhost: x\r\n\r\n"))
;; HEAD: the same headers, no body; a 304; Connection: close stops
(run (list "HEAD /hello HTTP/1.1\r\nHost: a\r\n\r\nGET /empty HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\nGET /hello HTTP/1.1\r\n\r\n"))
;; a body, arriving in pieces, with Expect: 100-continue
(run (list "POST /echo HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\nExpect: 100-continue\r\n\r\nab" "cde"))
;; HTTP/1.0: no chunks, the body ends at close
(run (list "GET /hello HTTP/1.0\r\nHost: old\r\n\r\n"))
;; refused: chunked upload, no version, absolute-form, a bad header
(run (list "POST /echo HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"))
(run (list "GET /hello\r\n\r\n"))
(run (list "GET http://a/hello HTTP/1.1\r\n\r\n"))
(run (list "GET /hello HTTP/1.1\r\nno colon here\r\n\r\n"))
;; a handler that never answers
(run (list "GET /nothing HTTP/1.1\r\n\r\n"))
;; => HTTP/1.1 200 OK|content-type: text/plain|transfer-encoding: chunked||7|hello, |b|example.com|0||HTTP/1.1 404 Not Found|content-length: 0||
;; => HTTP/1.1 200 OK|content-type: text/plain|transfer-encoding: chunked||HTTP/1.1 304 Not Modified|etag: "x"|connection: close||
;; => HTTP/1.1 100 Continue||HTTP/1.1 200 OK|content-length: 5||abcde
;; => HTTP/1.1 200 OK|content-type: text/plain|connection: close||hello, old
;; => HTTP/1.1 501 Not Implemented|content-type: text/plain|content-length: 20|connection: close||501 Not Implemented~
;; => HTTP/1.1 400 Bad Request|content-type: text/plain|content-length: 16|connection: close||400 Bad Request~
;; => HTTP/1.1 400 Bad Request|content-type: text/plain|content-length: 16|connection: close||400 Bad Request~
;; => HTTP/1.1 400 Bad Request|content-type: text/plain|content-length: 16|connection: close||400 Bad Request~
;; => HTTP/1.1 500 Internal Server Error|content-type: text/plain|content-length: 26|connection: close||500 Internal Server Error~
