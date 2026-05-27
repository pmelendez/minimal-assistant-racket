#lang racket

;; ===== ANSI HELPERS =====

(define (rgb-fg r g b) (format "\e[38;2;~a;~a;~am" r g b))
(define (rgb-bg r g b) (format "\e[48;2;~a;~a;~am" r g b))
(define reset       "\e[0m")
(define bold        "\e[1m")
(define dim         "\e[2m")
(define italic      "\e[3m")
(define begin-sync  "\e[?2026h")
(define end-sync    "\e[?2026l")
(define hide-cursor "\e[?25l")
(define show-cursor "\e[?25h")
(define clear-line    "\e[2K\r")
(define clear-to-end  "\e[J")
(define save-cursor   "\e7")
(define restore-cursor "\e8")
(define (move-up n) (format "\e[~aA" n))

;; ===== PALETTE & GLYPHS =====

(define C-bg        '(16  14  10))
(define C-panel     '(24  21  15))
(define C-text      '(235 228 210))
(define C-dim-c     '(138 130 112))
(define C-muted     '(110 103  87))
(define C-accent    '(212 165 116))
(define C-accent-dim '(138 109  74))
(define C-code-bg   '(20  17  12))
(define C-error     '(196  84  74))

(define fg-text       (apply rgb-fg C-text))
(define fg-dim-c      (apply rgb-fg C-dim-c))
(define fg-muted      (apply rgb-fg C-muted))
(define fg-accent     (apply rgb-fg C-accent))
(define fg-accent-dim (apply rgb-fg C-accent-dim))
(define fg-error      (apply rgb-fg C-error))
(define bg-panel      (apply rgb-bg C-panel))
(define bg-code       (apply rgb-bg C-code-bg))

(define (lerp-rgb a b t)
  (map (λ (x y) (inexact->exact (round (+ x (* t (- y x)))))) a b))

(define (pulse-alpha freq-hz)
  (* 0.5 (+ 1.0 (sin (* 2.0 pi freq-hz (/ (current-inexact-milliseconds) 1000.0))))))

(define (breathing-fg from-rgb to-rgb freq)
  (apply rgb-fg (lerp-rgb from-rgb to-rgb (pulse-alpha freq))))

;; Glyphs
(define G-user    "❯")
(define G-agent   "⟡")
(define G-think   "⌖")
(define G-tool    "│")
(define G-error   "⚠")
(define G-cursor  "▎")
(define G-dot     "●")
(define G-code    "░")
(define braille-frames #("⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"))

;; ===== BANNER =====

(define (print-banner)
  (define label (format "  ╭─ agent · ~a " MODEL))
  (define pad   (make-string (max 0 (- 55 (string-length label))) #\─))
  (displayln (string-append fg-accent label pad reset)))

(define (print-exit-banner)
  (newline)
  (displayln (string-append "  " fg-dim-c "╰─────────────────────────────────" reset)))

(define (print-separator)
  (newline)
  (displayln (string-append "  " fg-dim-c "─────" reset))
  (newline))

;; ===== STREAMING PARSER =====

;; Returns a procedure (parse-token! str) → (values think-delta resp-delta).
;; State is in closures: 'normal or 'thinking, with a partial-tag buffer.
(define (make-stream-parser)
  (define OPEN  "<think>")
  (define CLOSE "</think>")
  (define state 'normal)
  (define buf   "")

  ;; Is s a non-empty prefix of full? (i.e. does full start with s?)
  (define (prefix-of? s full)
    (and (not (string=? s ""))
         (<= (string-length s) (string-length full))
         (string=? s (substring full 0 (string-length s)))))

  ;; Process one character; returns (values think-out resp-out)
  (define (step! ch)
    (set! buf (string-append buf (string ch)))
    (define active-tag (if (eq? state 'normal) OPEN CLOSE))
    (cond
      ;; buf exactly matches the active tag → switch state, emit nothing
      [(string=? buf active-tag)
       (set! state (if (eq? state 'normal) 'thinking 'normal))
       (set! buf "")
       (values "" "")]
      ;; buf is a strict prefix of the active tag → hold, emit nothing yet
      [(prefix-of? buf active-tag)
       (values "" "")]
      ;; no match: emit the first char of buf as content; re-process the rest
      [else
       (define emit-ch (substring buf 0 1))
       (define rest    (substring buf 1))
       (set! buf "")
       ;; re-ingest remaining chars
       (let loop ([cs (string->list rest)] [td emit-ch] [rd ""])
         (if (null? cs)
             (if (eq? state 'thinking)
                 (values (string-append td) rd)
                 (values td (string-append rd)))
             (let-values ([(t r) (step! (car cs))])
               (loop (cdr cs)
                     (string-append td t)
                     (string-append rd r)))))]))

  ;; Public: parse a multi-char token
  (define (parse-token! token)
    (let loop ([cs (string->list token)] [td ""] [rd ""])
      (if (null? cs)
          (values td rd)
          (let-values ([(t r) (step! (car cs))])
            (loop (cdr cs)
                  (string-append td t)
                  (string-append rd r))))))

  parse-token!)

;; ===== TEXT TYPE RENDERERS =====

(define CODE-WIDTH 70)

(define (render-user-committed msg)
  (displayln (string-append "  " fg-accent-dim G-user " " reset fg-text msg reset)))

(define (render-agent-line content)
  (displayln (string-append "  " fg-accent-dim G-agent reset " " fg-text content reset)))

(define (render-agent-continuation content)
  (displayln (string-append "    " fg-text content reset)))

(define (render-think-header)
  (displayln (string-append "  " fg-accent-dim italic G-think " thinking" reset)))

(define (render-think-line line)
  (displayln (string-append "    " fg-muted italic line reset)))

(define (render-code-header lang)
  (displayln (string-append "  " fg-dim-c "· " (if (string=? lang "") "text" lang) reset)))

(define (render-code-line line)
  (let* ([padlen (- CODE-WIDTH 4 (string-length line))]
         [pad    (if (> padlen 0) (make-string padlen #\space) "")]
         [content (string-append "    " line pad)])
    (displayln (string-append bg-code fg-accent-dim G-code reset
                              bg-code " " fg-text content reset "\e[K"))))

(define (render-tool-header name)
  (displayln (string-append "  " fg-accent-dim G-tool " " name reset)))

(define (render-tool-command cmd)
  (displayln (string-append "  " fg-accent-dim G-tool reset bg-panel " $ " fg-text cmd reset)))

(define (render-tool-output-line line)
  (let ([trimmed (if (> (string-length line) 70) (substring line 0 70) line)])
    (displayln (string-append "  " fg-accent-dim G-tool reset bg-panel " " fg-dim-c trimmed reset))))

(define (render-error msg)
  (displayln (string-append "  " bold fg-error G-error " " msg reset)))

;; Render a completed response body, handling fenced code blocks
(define (render-response-block text)
  (let ([in-code   #f]
        [lang      ""]
        [first-line #t])
    (for ([line (string-split text "\n")])
      (cond
        [(and (not in-code) (>= (string-length line) 3)
              (string=? (substring line 0 3) "```"))
         (set! lang (substring line 3))
         (set! in-code #t)
         (set! first-line #f)
         (render-code-header lang)]
        [(and in-code (string=? (string-trim line) "```"))
         (set! in-code #f)]
        [in-code  (render-code-line line)]
        [first-line
         (set! first-line #f)
         (render-agent-line line)]
        [else
         (render-agent-continuation line)]))))

;; ===== LIST UTILITIES =====

(define (last lst)
  (cond [(null? lst) (error "last: empty list")]
        [(null? (cdr lst)) (car lst)]
        [else (last (cdr lst))]))

(define (drop-last lst)
  (cond [(or (null? lst) (null? (cdr lst))) '()]
        [else (cons (car lst) (drop-last (cdr lst)))]))

;; ===== ANIMATIONS & LIVE REGION =====

(define live-line-count (box 0))
(define live-lock       (make-semaphore 1))

(define (draw-live! content)
  (semaphore-wait live-lock)
  (let ([prev   (unbox live-line-count)]
        [nlines (length (filter (λ (c) (char=? c #\newline)) (string->list content)))])
    (display begin-sync)
    (when (> prev 0)
      (display (move-up prev))
      (display clear-to-end))
    (display content)
    (set-box! live-line-count nlines)
    (display end-sync)
    (flush-output))
  (semaphore-post live-lock))

(define (clear-live!)
  (draw-live! ""))

;; Build live region strings

(define (live-idle tick)
  (let* ([n       (modulo tick 4)]
         [dots    (make-string n #\.)]
         [col     (breathing-fg C-accent-dim C-accent 1.0)])
    (string-append "  " col G-dot reset fg-dim-c " thinking" dots reset "\n")))

(define (live-thinking _lines)
  (let* ([ms   (current-inexact-milliseconds)]
         [n    (modulo (inexact->exact (floor (/ ms 200))) 4)]
         [dots (make-string n #\.)]
         [col  (breathing-fg C-accent-dim C-accent 2.0)])
    (string-append "  " col italic G-think reset fg-muted italic " thinking" dots reset "\n")))

(define (live-response _lines)
  (let ([col (breathing-fg C-accent-dim C-accent 1.0)])
    (string-append "  " col G-agent reset "\n")))

(define (live-tool cmd elapsed-ms shimmer-pos)
  (let* ([fi      (modulo (inexact->exact (floor (/ elapsed-ms 80)))
                          (vector-length braille-frames))]
         [spin    (vector-ref braille-frames fi)]
         [secs    (/ (inexact->exact (round (* elapsed-ms 0.1))) 100.0)]
         [rword   "running"]
         [rlen    (string-length rword)]
         [sp      (modulo shimmer-pos rlen)]
         [shimlit (string-append
                   fg-dim-c (substring rword 0 sp)
                   fg-text  (substring rword sp (+ sp 1))
                   fg-dim-c (substring rword (+ sp 1) rlen) reset)])
    (string-append "  " fg-accent-dim G-tool reset bg-panel " "
                   fg-accent spin reset " " shimlit " "
                   fg-text (format "~as" (~r secs #:precision '(= 1))) reset "\n")))

;; Spawn an animation thread. Set done-box to #t to stop it.
;; mode: 'idle | 'thinking | 'response | 'tool
(define (start-anim! #:mode mode
                     #:think-box [think-box #f]
                     #:resp-box  [resp-box #f]
                     #:tool-cmd  [tool-cmd ""]
                     #:start-ms  [start-ms (current-inexact-milliseconds)]
                     #:done-box  done-box)
  (thread
   (λ ()
     (let loop ([tick 0] [shimmer 0] [shim-ms 0.0] [last-ms start-ms])
       (unless (unbox done-box)
         (let* ([now     (current-inexact-milliseconds)]
                [elapsed (- now start-ms)]
                [content (case mode
                           [(idle)
                            (live-idle tick)]
                           [(thinking)
                            (live-thinking (if think-box (unbox think-box) '()))]
                           [(response)
                            (live-response (if resp-box (unbox resp-box) '()))]
                           [(tool)
                            (live-tool tool-cmd elapsed shimmer)]
                           [else ""])])
           (draw-live! content)
           (let* ([new-shim-ms (+ shim-ms (- now last-ms))]
                  [new-shimmer (if (>= new-shim-ms 120)
                                   (modulo (+ shimmer 1) 7)
                                   shimmer)]
                  [new-shim-ms2 (if (>= new-shim-ms 120)
                                    (- new-shim-ms 120)
                                    new-shim-ms)])
             (sleep 0.033)
             (loop (+ tick 1) new-shimmer new-shim-ms2 now))))))))

;; Append a delta to a lines-box (list of strings, last = current line)
(define (lines-box-append! b delta)
  (let* ([cur   (unbox b)]
         [parts (string-split delta "\n" #:trim? #f)])
    (if (null? cur)
        (set-box! b parts)
        (let ([merged (append (drop-last cur)
                              (cons (string-append (last cur) (car parts))
                                    (cdr parts)))])
          (set-box! b merged)))))

;; ===== HTTP + SSE =====

(require net/http-client
         json
         racket/format)

(define API-HOST "localhost")
(define API-PORT 11434)
(define API-PATH "/v1/chat/completions")
;;(define MODEL    (or (getenv "AGENT_MODEL") "llama3.2"))
(define MODEL    (or (getenv "AGENT_MODEL") "gemma4:31b-cloud"))

(define TOOLS
  (list
   (hash 'type "function"
         'function (hash 'name "bash"
                         'description "Execute a bash shell command."
                         'parameters (hash 'type "object"
                                           'properties
                                           (hash 'command
                                                 (hash 'type "string"
                                                       'description "Shell command to run"))
                                           'required (list "command"))))))

(define (build-request messages)
  (hash 'model       MODEL
        'messages    messages
        'tools       TOOLS
        'tool_choice "auto"
        'stream      #t))

;; Stream a completion. Calls on-think/on-resp with string deltas.
;; Returns (values think-text resp-text tool-calls-hash).
;; tool-calls-hash maps index → accumulated partial call hash.
;; Merge a streaming tool-call delta chunk into tc-map.
(define (merge-tc-delta! tc-map tc)
  (define idx (hash-ref tc 'index 0))
  (define entry
    (hash-ref! tc-map idx
               (λ ()
                 (define e (make-hash))
                 (hash-set! e 'index idx)
                 (hash-set! e 'id "")
                 (hash-set! e 'name "")
                 (hash-set! e 'arguments "")
                 e)))
  (when (hash-ref tc 'id #f)
    (hash-set! entry 'id (hash-ref tc 'id "")))
  (define fn (hash-ref tc 'function #f))
  (when fn
    (when (hash-ref fn 'name #f)
      (hash-set! entry 'name
                 (string-append (hash-ref entry 'name "")
                                (hash-ref fn 'name ""))))
    (when (hash-ref fn 'arguments #f)
      (hash-set! entry 'arguments
                 (string-append (hash-ref entry 'arguments "")
                                (hash-ref fn 'arguments ""))))))

;; Process one parsed SSE JSON object.
(define (process-chunk! obj parser think-acc-box resp-acc-box tc-map on-think on-resp)
  (define choices (hash-ref obj 'choices #f))
  (unless (or (not choices) (null? choices))
    (define delta   (hash-ref (car choices) 'delta (hash)))
    (define content (hash-ref delta 'content #f))
    (define tcs     (hash-ref delta 'tool_calls #f))
    (when content
      (define-values (td rd) (parser content))
      (when (not (string=? td ""))
        (set-box! think-acc-box (string-append (unbox think-acc-box) td))
        (on-think td))
      (when (not (string=? rd ""))
        (set-box! resp-acc-box (string-append (unbox resp-acc-box) rd))
        (on-resp rd)))
    (when tcs
      (for ([tc (if (list? tcs) tcs (vector->list tcs))])
        (merge-tc-delta! tc-map tc)))))

(define (stream-completion messages on-think on-resp)
  (define body  (jsexpr->bytes (build-request messages)))
  (define conn  (http-conn-open API-HOST #:port API-PORT))
  (http-conn-send! conn API-PATH
                   #:method #"POST"
                   #:data body
                   #:content-decode '()
                   #:headers (list (string->bytes/utf-8
                                    (format "Content-Type: application/json"))
                                   (string->bytes/utf-8
                                    (format "Content-Length: ~a" (bytes-length body)))))
  (define-values (_status _headers resp-port)
    (http-conn-recv! conn #:method #"POST" #:close? #t))
  (define parser      (make-stream-parser))
  (define think-acc   (box ""))
  (define resp-acc    (box ""))
  (define tc-map      (make-hash))
  (let read-loop ()
    (define raw (read-line resp-port 'any))
    (unless (eof-object? raw)
      (define s (string-trim raw))
      (when (and (>= (string-length s) 6)
                 (string=? (substring s 0 6) "data: "))
        (define data (substring s 6))
        (unless (string=? data "[DONE]")
          (with-handlers ([exn:fail? void])
            (process-chunk! (string->jsexpr data)
                            parser think-acc resp-acc tc-map
                            on-think on-resp))))
      (read-loop)))
  (values (unbox think-acc) (unbox resp-acc) tc-map))

;; ===== BASH TOOL =====

(require racket/system)

(define (run-bash cmd)
  (define-values (proc stdout-in stdin-out _err)
    (subprocess #f #f 'stdout "/bin/sh" "-c" cmd))
  (define result (port->string stdout-in))
  (subprocess-wait proc)
  (close-input-port stdout-in)
  (close-output-port stdin-out)
  result)

;; Execute a tool-call entry (from tc-map), return output string.
(define (execute-tool! entry)
  (define name (hash-ref entry 'name ""))
  (cond
    [(string=? name "bash")
     (define args
       (with-handlers ([exn:fail? (λ _ (hash))])
         (string->jsexpr (hash-ref entry 'arguments "{}"))))
     (define cmd (if (hash? args) (hash-ref args 'command "") ""))
     (render-tool-header "bash")
     (render-tool-command cmd)
     (define start-ms (current-inexact-milliseconds))
     (define done-box (box #f))
     (define anim (start-anim! #:mode 'tool
                               #:tool-cmd cmd
                               #:start-ms start-ms
                               #:done-box done-box))
     (define output (run-bash cmd))
     (set-box! done-box #t)
     (thread-wait anim)
     (clear-live!)
     (for ([line (string-split output "\n")])
       (render-tool-output-line line))
     output]
    [else
     (render-error (format "Unknown tool: ~a" name))
     ""]))

;; ===== AGENT LOOP =====

(define history (box '()))

(define (push-message! role content)
  (set-box! history (append (unbox history)
                            (list (hash 'role role 'content content)))))

(define (push-tool-result! tool-call-id content)
  (set-box! history (append (unbox history)
                            (list (hash 'role       "tool"
                                        'tool_call_id tool-call-id
                                        'content    content)))))

;; One agent turn: stream, render, handle tool calls, loop if needed.
(define (run-turn! user-msg)
  (push-message! "user" user-msg)

  (let turn-loop ()
    (define think-box    (box '()))
    (define resp-box     (box '()))
    (define stream-phase (box 'idle))  ; 'idle | 'thinking | 'response
    (define done-box     (box #f))
    (define anim         (start-anim! #:mode 'idle #:done-box done-box))

    (define (stop-anim!)
      (set-box! done-box #t)
      (thread-wait anim)
      (clear-live!))

    (define (on-think delta)
      (when (eq? (unbox stream-phase) 'idle)
        (stop-anim!)
        (render-think-header)
        (set-box! stream-phase 'thinking)
        (set! done-box (box #f))
        (set! anim (start-anim! #:mode 'thinking
                                #:think-box think-box
                                #:done-box done-box)))
      (lines-box-append! think-box delta))

    (define (on-resp delta)
      (when (memq (unbox stream-phase) '(idle thinking))
        (define was-thinking (eq? (unbox stream-phase) 'thinking))
        (stop-anim!)
        (when was-thinking
          (for ([line (unbox think-box)])
            (render-think-line line)))
        (set-box! stream-phase 'response)
        (set! done-box (box #f))
        (set! anim (start-anim! #:mode 'response
                                #:resp-box resp-box
                                #:done-box done-box)))
      (lines-box-append! resp-box delta))

    ;; Run the HTTP stream
    (define-values (think-text resp-text tc-map)
      (with-handlers ([exn:fail?
                       (λ (e)
                         (stop-anim!)
                         (render-error (exn-message e))
                         (values "" "" (make-hash)))])
        (stream-completion (unbox history) on-think on-resp)))

    ;; Stop animation and flush remaining static content
    (stop-anim!)

    (when (and (eq? (unbox stream-phase) 'thinking)
               (not (string=? think-text "")))
      (for ([line (unbox think-box)])
        (render-think-line line)))

    (when (not (string=? resp-text ""))
      (render-response-block resp-text))

    ;; Add assistant message to history
    (define tcs-sorted
      (sort (hash-values tc-map) < #:key (λ (tc) (hash-ref tc 'index 0))))
    (if (null? tcs-sorted)
        (push-message! "assistant" resp-text)
        (set-box! history
                  (append (unbox history)
                          (list (hash 'role       "assistant"
                                      'content    (if (string=? resp-text "") 'null resp-text)
                                      'tool_calls (map (λ (tc)
                                                         (hash 'id       (hash-ref tc 'id "")
                                                               'type     "function"
                                                               'function (hash 'name      (hash-ref tc 'name "")
                                                                               'arguments (hash-ref tc 'arguments ""))))
                                                       tcs-sorted))))))

    ;; Execute tool calls and re-run if any
    (unless (null? tcs-sorted)
      (for ([tc tcs-sorted])
        (define output (execute-tool! tc))
        (push-tool-result! (hash-ref tc 'id "tc-0") output))
      (turn-loop))))

;; ===== MAIN =====

(define (read-user-input)
  (display (string-append "  " fg-accent bold G-user " " reset fg-text))
  (flush-output)
  (define line (read-line (current-input-port) 'any))
  (display reset)
  (flush-output)
  line)

(define (main)
  (print-banner)
  (newline)
  (push-message! "system"
                 "You are a helpful coding assistant. Use the bash tool to run commands. Be concise.")
  (let loop ([first? #t])
    (unless first? (print-separator))
    (define raw (read-user-input))
    (cond
      [(eof-object? raw)
       (print-exit-banner)]
      [(member (string-trim raw) '("exit" "quit"))
       (print-exit-banner)]
      [else
       ;; Erase the raw echo line and reprint as committed user message
       (display "\e[A\e[2K\r")
       (render-user-committed (string-trim raw))
       (define cust (make-custodian))
       (with-handlers ([exn:break?
                        (λ (_)
                          (custodian-shutdown-all cust)
                          (display show-cursor)
                          (display reset)
                          (newline)
                          (render-error "interrupted"))])
         (dynamic-wind
           (λ () (display hide-cursor) (flush-output))
           (λ () (parameterize ([current-custodian cust])
                   (run-turn! (string-trim raw))))
           (λ () (display show-cursor) (display reset) (flush-output))))
       (loop #f)])))

(main)
