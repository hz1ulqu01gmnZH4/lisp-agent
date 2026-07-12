#!/bin/sh
exec guile --no-auto-compile -s "$0" "$@"
!#
;;; agent.scm — a minimal homoiconic coding agent for a local llama-server.
;;;
;;; The model does not emit JSON tool calls; it emits S-EXPRESSIONS.
;;; Each assistant reply is one s-expr like (sh "ls") which this agent
;;; `read`s and evaluates against a tool registry — program as data.
;;;
;;; Self-scaffolding: the model can call
;;;   (new-tool (NAME ARG ...) "DOC" BODY ...)
;;; to define a new tool in Scheme at runtime. The defining s-expr is
;;; re-serialized with `write` into scaffold.scm and reloaded on startup, so the
;;; agent's capabilities persist and grow per environment.
;;;
;;; Usage:
;;;   ./agent.scm "task description"     one-shot task
;;;   ./agent.scm                        interactive CLI: persistent conversation,
;;;                                      streamed output, readline history,
;;;                                      /help /tools /env /scaffold /new /quit
;;;   ./agent.scm --selftest             offline self-tests (no server)
;;;
;;; Config env vars:
;;;   LLAMA_URL       (default http://127.0.0.1:8080)
;;;   AGENT_SCAFFOLD  (default scaffold.scm in cwd)
;;;   AGENT_MAX_TURNS (default 30)

(use-modules (web client) (web uri) (web response)
             (ice-9 popen) (ice-9 textual-ports) (ice-9 match)
             (ice-9 format) (ice-9 receive)
             (ice-9 rdelim)             ; read-line etc. for scaffolded tools
             (rnrs bytevectors)
             (srfi srfi-1))

(setlocale LC_ALL "")

;;; ---------------------------------------------------------------- config

(define api-base      (or (getenv "LLAMA_URL") "http://127.0.0.1:8080"))
(define scaffold-file (or (getenv "AGENT_SCAFFOLD") "scaffold.scm"))
(define max-turns
  (let ((v (or (getenv "AGENT_MAX_TURNS") "30")))
    (or (string->number v)
        (error "AGENT_MAX_TURNS is not a number:" v))))
(define max-result-chars 6000)
(define agent-module  (current-module))
(define model #f)                       ; detected from the server at startup

(define color-output? (isatty? (current-output-port)))

(define (tint code s)
  "Wrap S in an ANSI color CODE when stdout is a terminal."
  (if color-output?
      (string-append "\x1b;[" code "m" s "\x1b;[0m")
      s))

;;; ------------------------------------------------------- JSON, minimal
;;; Objects are alists with string keys, arrays are vectors,
;;; null is the symbol 'null.

(define (json-escape s)
  (list->string
   (append-map
    (lambda (c)
      (case c
        ((#\") '(#\\ #\"))
        ((#\\) '(#\\ #\\))
        ((#\newline) '(#\\ #\n))
        ((#\return)  '(#\\ #\r))
        ((#\tab)     '(#\\ #\t))
        (else (if (< (char->integer c) 32)
                  (string->list (format #f "\\u~4,'0x" (char->integer c)))
                  (list c)))))
    (string->list s))))

(define (scm->json x)
  (cond
   ((eq? x #t) "true")
   ((eq? x #f) "false")
   ((eq? x 'null) "null")
   ((number? x) (number->string
                 (if (and (exact? x) (not (integer? x))) (exact->inexact x) x)))
   ((string? x) (string-append "\"" (json-escape x) "\""))
   ((vector? x) (string-append
                 "[" (string-join (map scm->json (vector->list x)) ",") "]"))
   ((list? x)   (string-append
                 "{" (string-join
                      (map (lambda (p)
                             (string-append (scm->json (car p)) ":"
                                            (scm->json (cdr p))))
                           x) ",") "}"))
   (else (error "scm->json: cannot encode" x))))

(define (jread port)
  (define (skip-ws)
    (let ((c (peek-char port)))
      (when (and (char? c) (char-whitespace? c))
        (read-char port) (skip-ws))))
  (define (expect str)
    (string-for-each
     (lambda (c)
       (unless (eqv? c (read-char port)) (error "json: expected" str)))
     str))
  (define (read-str)
    (read-char port)                    ; opening quote
    (let loop ((acc '()))
      (let ((c (read-char port)))
        (cond
         ((eof-object? c) (error "json: unterminated string"))
         ((char=? c #\") (list->string (reverse acc)))
         ((char=? c #\\)
          (let ((e (read-char port)))
            (case e
              ((#\" #\\ #\/) (loop (cons e acc)))
              ((#\b) (loop (cons #\backspace acc)))
              ((#\f) (loop (cons #\page acc)))
              ((#\n) (loop (cons #\newline acc)))
              ((#\r) (loop (cons #\return acc)))
              ((#\t) (loop (cons #\tab acc)))
              ((#\u)
               (let* ((hex4 (lambda ()
                              (string->number
                               (list->string (list (read-char port) (read-char port)
                                                   (read-char port) (read-char port)))
                               16)))
                      (u (hex4)))
                 (cond
                  ;; surrogate pair
                  ((and (>= u #xD800) (<= u #xDBFF))
                   (expect "\\u")
                   (let ((lo (hex4)))
                     (loop (cons (integer->char
                                  (+ #x10000 (* (- u #xD800) #x400) (- lo #xDC00)))
                                 acc))))
                  (else (loop (cons (integer->char u) acc))))))
              (else (error "json: bad escape" e)))))
         (else (loop (cons c acc)))))))
  (define (read-num)
    (let loop ((acc '()))
      (let ((c (peek-char port)))
        (if (and (char? c) (string-index "-+.eE0123456789" c))
            (begin (read-char port) (loop (cons c acc)))
            (or (string->number (list->string (reverse acc)))
                (error "json: bad number"))))))
  (skip-ws)
  (let ((c (peek-char port)))
    (cond
     ((eof-object? c) (error "json: unexpected eof"))
     ((char=? c #\{)
      (read-char port) (skip-ws)
      (if (eqv? (peek-char port) #\})
          (begin (read-char port) '())
          (let loop ((acc '()))
            (skip-ws)
            (let* ((k (read-str)) (_ (begin (skip-ws) (expect ":")))
                   (v (jread port)))
              (skip-ws)
              (case (read-char port)
                ((#\,) (loop (cons (cons k v) acc)))
                ((#\}) (reverse (cons (cons k v) acc)))
                (else (error "json: bad object")))))))
     ((char=? c #\[)
      (read-char port) (skip-ws)
      (if (eqv? (peek-char port) #\])
          (begin (read-char port) #())
          (let loop ((acc '()))
            (let ((v (jread port)))
              (skip-ws)
              (case (read-char port)
                ((#\,) (loop (cons v acc)))
                ((#\]) (list->vector (reverse (cons v acc))))
                (else (error "json: bad array")))))))
     ((char=? c #\") (read-str))
     ((char=? c #\t) (expect "true") #t)
     ((char=? c #\f) (expect "false") #f)
     ((char=? c #\n) (expect "null") 'null)
     (else (read-num)))))

(define (json-parse str) (call-with-input-string str jread))

(define (jref obj . keys)
  (fold (lambda (k acc)
          (cond
           ((and (string? k) (list? acc))
            (let ((p (assoc k acc)))
              (unless p (error "jref: key not found" k))
              (cdr p)))
           ((and (integer? k) (vector? acc)) (vector-ref acc k))
           (else (error "jref: cannot index with" k))))
        obj keys))

;;; ---------------------------------------------------------------- HTTP

(define (detect-model)
  (catch #t
    (lambda ()
      (receive (resp body)
          (http-get (string->uri (string-append api-base "/v1/models")))
        (let ((text (if (bytevector? body) (utf8->string body) body)))
          (jref (json-parse text) "data" 0 "id"))))
    (lambda (key . args)
      (error (format #f "cannot reach llama-server at ~a (~a ~s)"
                     api-base key args)))))

;;; --------------------------------------------------------------- shell

(define (sh-capture cmd)
  "Run CMD via the shell, merging stderr. Returns (values output exit-code);
death by signal N is reported as 128+N (shell convention)."
  (let* ((port   (open-input-pipe (string-append cmd " 2>&1")))
         (out    (get-string-all port))
         (status (close-pipe port)))
    (values out (or (status:exit-val status)
                    (+ 128 (status:term-sig status))))))

(define (atomic-write path content)
  "Write CONTENT to PATH via temp file + rename, so a mid-write failure
never leaves a truncated target."
  (let ((tmp (string-append path ".tmp." (number->string (getpid)))))
    (call-with-output-file tmp (lambda (p) (put-string p content)))
    (rename-file tmp path)))

;;; -------------------------------------------------------- tool registry
;;; *tools* : alist of (name params doc proc). The registry is itself the
;;; source of the system prompt — tools self-describe.

(define *tools* '())
(define *scaffolded* '())

(define (register-tool! name params doc proc)
  (set! *tools* (assq-set! *tools* name (list params doc proc))))

(define (install-tool! form persist?)
  "FORM is (new-tool (NAME ARG ...) DOC BODY ...). Compiles BODY into a
tool, registers it, and (when PERSIST?) appends FORM to the scaffold file."
  (match form
    (('new-tool ((? symbol? name) params ...) (? string? doc) body ..1)
     (let ((proc (eval `(lambda ,params ,@body) agent-module)))
       ;; persist BEFORE registering: if the disk write fails, the registry
       ;; must not diverge from what will be reloaded next session
       (when persist?
         (let ((p (open-file scaffold-file "a")))
           (write form p) (newline p) (close-port p)))
       (register-tool! name params doc proc)
       (set! *scaffolded* (cons name *scaffolded*))
       (format #f "tool ~a installed~a" name
               (if persist? (format #f " and persisted to ~a" scaffold-file) ""))))
    (_ (error "new-tool: expected (new-tool (name arg ...) \"doc\" body ...)"
              form))))

(define (load-scaffold!)
  "Reload previously self-scaffolded tools (program as data on disk).
A form that reads but fails to install is skipped WITH a loud warning so
one bad tool cannot take down every other persisted tool; an unreadable
file (truncated write) still fails hard — there is no way to resync."
  (when (file-exists? scaffold-file)
    (call-with-input-file scaffold-file
      (lambda (p)
        (let loop ()
          (let ((form (read p)))
            (unless (eof-object? form)
              (catch #t
                (lambda () (install-tool! form #f))
                (lambda (key . kargs)
                  (format #t "~a~%"
                          (tint "31" (format #f "WARNING: skipped bad scaffold form ~s (~a ~s)"
                                             form key kargs)))))
              (loop))))))))

;;; builtin tools — registration order = order shown to the model

(register-tool! 'sh '(command)
  "Run a shell command (stderr merged); returns exit code and output."
  (lambda (command)
    (receive (out code) (sh-capture command)
      (format #f "exit=~a~%~a" code out))))

(register-tool! 'read-file '(path)
  "Return the contents of a file."
  (lambda (path) (call-with-input-file path get-string-all)))

(register-tool! 'write-file '(path content)
  "Create or overwrite a file with the given content string."
  (lambda (path content)
    (atomic-write path content)
    (format #f "wrote ~a (~a chars)" path (string-length content))))

(register-tool! 'edit-file '(path old new)
  "Replace the first occurrence of the exact string OLD with NEW in a file."
  (lambda (path old new)
    (let* ((text (call-with-input-file path get-string-all))
           (i (string-contains text old)))
      (unless i (error "edit-file: old string not found in" path))
      (atomic-write path (string-append (substring text 0 i) new
                                        (substring text (+ i (string-length old)))))
      (format #f "edited ~a" path))))

(register-tool! 'eval-scm '(expr)
  "Evaluate a Scheme expression inside the agent's own running process."
  (lambda (expr) (format #f "~s" (eval expr agent-module))))

(register-tool! 'new-tool '((name arg ...) doc-string body ...)
  "Define a NEW tool in Scheme; immediately callable and persisted for future sessions."
  (lambda (sig doc . body)
    (install-tool! (cons* 'new-tool sig doc body) #t)))

;; (done ...) is intercepted by run-task before dispatch; this entry exists
;; so it self-describes in the system prompt like every other tool
(register-tool! 'done '(summary)
  "Finish: report the result of the task to the user."
  (lambda (summary) summary))

;;; ----------------------------------------------------------- dispatch

(define (truncate-str s n)
  (if (> (string-length s) n)
      (string-append (substring s 0 n)
                     (format #f "~%...[truncated ~a chars]"
                             (- (string-length s) n)))
      s))

(define (dispatch expr)
  "Evaluate one tool-call s-expr from the model. Errors are returned as
strings so the model sees them and can self-correct; they are not hidden."
  (match expr
    (((? symbol? name) args ...)
     (let ((entry (assq-ref *tools* name)))
       (if entry
           (catch #t
             (lambda ()
               (let ((r (apply (third entry) args)))
                 (if (string? r) r (format #f "~s" r))))
             (lambda (key . kargs)
               (format #f "ERROR ~a: ~s" key kargs)))
           (format #f "ERROR: unknown tool ~s — available: ~s"
                   name (map car *tools*)))))
    (_ (format #f "ERROR: not a tool call: ~s" expr))))

;;; ------------------------------------------ environment self-adaptation

(define (probe-env)
  (define (cap cmd)
    (receive (out code) (sh-capture cmd)
      (if (zero? code)
          (string-trim-right out)
          ;; a failed probe must be visible, not silently empty
          (format #f "[probe failed, exit=~a] ~a" code (string-trim-right out)))))
  (format #f "os: ~a~%cwd: ~a~%available commands: ~a~%directory listing (first 40 entries):~%~a~%scaffolded tools loaded: ~a"
          (cap "uname -srm")
          (getcwd)
          (cap (string-append
                "for c in git rg jq curl python3 uv node npm make gcc cargo go "
                "guile sqlite3 docker podman; do command -v $c >/dev/null 2>&1 "
                "&& printf '%s ' $c; done"))
          (cap "ls -aF | head -40")
          (if (null? *scaffolded*) "none" (format #f "~s" *scaffolded*))))

(define (system-prompt)
  (string-append
   "You are a coding agent controlling a real machine through tools.\n"
   "STRICT PROTOCOL: every reply must be EXACTLY ONE s-expression — no prose,"
   " no markdown, no code fences. String arguments are double-quoted Scheme"
   " strings (escape inner quotes and backslashes).\n\n"
   "Tools (call as shown):\n"
   (string-join
    (map (match-lambda
           ((name params doc proc)
            (format #f "  (~a~{ ~a~}) — ~a" name params doc)))
         (reverse *tools*))
    "\n")
   "\n\nHomoiconic powers — the agent is a Guile Scheme process and your"
   " s-expressions are its program:\n"
   "- (eval-scm EXPR) runs EXPR inside the agent itself; e.g."
   " (eval-scm (map car *tools*)) lists tools, and you may inspect or modify"
   " any agent state.\n"
   "- (new-tool (NAME ARG ...) \"DOC\" BODY ...) defines a new tool whose BODY"
   " is Scheme; it is callable immediately as (NAME ...) and persisted to"
   " scaffold.scm for future sessions. Inside BODY you can use (sh-capture CMD)"
   " which returns output and exit code as two values. If the environment makes"
   " a task awkward or repetitive, scaffold a tool for it first, then use it.\n\n"
   "Environment (probed at startup):\n" (probe-env) "\n\n"
   "Rules:\n"
   "- One tool call per reply; results arrive as a user message starting with"
   " RESULT:.\n"
   "- The FIRST well-formed s-expression in your reply is executed — never"
   " write a tool call you do not intend to run right now.\n"
   "- Keep shell commands non-interactive.\n"
   "- Verify your work (read back files, run the code) before calling (done ...).\n"
   "- When the task is complete, call (done \"summary\") — exactly one string"
   " argument."))

;;; ----------------------------------------------------------- chat loop

(define (msg role content) `(("role" . ,role) ("content" . ,content)))

(define (sse-extract line)
  "Parse one SSE line from a streaming chat completion.
Returns (values KIND TEXT): KIND is 'content, 'reasoning, 'done, or #f."
  (cond
   ((string=? line "data: [DONE]") (values 'done #f))
   ((not (string-prefix? "data: " line)) (values #f #f))
   (else
    (let ((j (json-parse (substring line 6))))
      (cond
       ((assoc "error" j)
        (error "llama-server stream error:" (substring line 6)))
       ((assoc "choices" j)
        (let* ((delta (jref j "choices" 0 "delta"))
               (field (lambda (k)
                        (let ((p (assoc k delta)))
                          (and p (string? (cdr p)) (cdr p))))))
          (cond
           ((field "content")           => (lambda (t) (values 'content t)))
           ((field "reasoning_content") => (lambda (t) (values 'reasoning t)))
           (else (values #f #f)))))
       (else (error "sse: unexpected payload:" line)))))))

(define (chat-stream messages)
  "Stream a chat completion, printing reasoning dimmed and content as it
arrives. Returns the full assistant content string."
  (receive (resp port)
      (http-post (string->uri (string-append api-base "/v1/chat/completions"))
                 #:body (string->utf8
                         (scm->json `(("model"    . ,model)
                                      ("stream"   . #t)
                                      ("messages" . ,(list->vector messages)))))
                 #:headers '((content-type . (application/json)))
                 #:streaming? #t)
    (unless (= 200 (response-code resp))
      (error "llama-server error" (response-code resp) (get-string-all port)))
    (let loop ((chunks '()) (mode 'start))
      (define (finish)
        (when (memq mode '(reasoning content)) (newline))
        (close-port port)
        (let ((content (string-concatenate (reverse chunks))))
          (when (string-null? (string-trim-both content))
            (error "model returned no content"))
          content))
      (let ((line (get-line port)))
        (if (eof-object? line)
            (finish)
            (receive (kind text) (sse-extract (string-trim-right line))
              (case kind
                ((done) (finish))
                ((reasoning)
                 (display (tint "2" text)) (force-output)
                 (loop chunks 'reasoning))
                ((content)
                 (when (eq? mode 'reasoning) (newline))
                 (display text) (force-output)
                 (loop (cons text chunks) 'content))
                (else (loop chunks mode)))))))))

(define (strip-think s)
  (let ((end (string-contains s "</think>")))
    (cond
     (end (substring s (+ end (string-length "</think>"))))
     ;; unterminated <think>: drop the reasoning too — a tool call inside it
     ;; is hypothetical text, never a decision to execute
     ((string-contains s "<think>") => (lambda (i) (substring s 0 i)))
     (else s))))

(define (extract-sexpr s)
  "Find the first readable (symbol ...) form in S, preferring known tools."
  (define (try pred)
    (let loop ((i (string-index s #\()))
      (and i
           (or (catch #t
                 (lambda ()
                   (let ((x (call-with-input-string (substring s i) read)))
                     (and (pair? x) (symbol? (car x)) (pred x) x)))
                 (lambda _ #f))
               (loop (string-index s #\( (1+ i)))))))
  (or (try (lambda (x) (assq (car x) *tools*)))
      (try (lambda (x) #t))))

(define (run-task messages task)
  "Run one task to completion inside MESSAGES (a live conversation).
Returns the updated message list including the final exchange."
  (let loop ((msgs (append messages (list (msg "user" task))))
             (turn 1))
    (when (> turn max-turns)
      (error (format #f "gave up: exceeded ~a turns" max-turns)))
    (format #t "~a~%" (tint "36" (format #f "── turn ~a" turn)))
    (let* ((raw     (chat-stream msgs))
           (visible (string-trim-both (strip-think raw)))
           (expr    (extract-sexpr visible)))
      (define (retry note)
        (format #t "~a~%" (tint "31" note))
        (loop (append msgs (list (msg "assistant" visible)
                                 (msg "user" (string-append "RESULT:\nERROR: " note))))
              (1+ turn)))
      (cond
       ((not expr)
        (retry "reply contained no valid tool s-expression; reply with exactly one, e.g. (sh \"ls\")"))
       ;; well-formed (done "summary") — anything else named done is a
       ;; protocol violation fed back like every other malformed call
       ((and (eq? (car expr) 'done)
             (pair? (cdr expr)) (null? (cddr expr)) (string? (cadr expr)))
        (format #t "~%~a~%~a~%"
                (tint "1;32" (format #f "=== done after ~a turn~p ===" turn turn))
                (cadr expr))
        (append msgs (list (msg "assistant" visible))))
       ((eq? (car expr) 'done)
        (retry "done takes exactly one string argument: (done \"summary\")"))
       (else
        (format #t "~a~%" (tint "33" (truncate-str (format #f "→ ~s" expr) 300)))
        (let ((result (truncate-str (dispatch expr) max-result-chars)))
          (format #t "~a~%" (truncate-str result 1500))
          (loop (append msgs (list (msg "assistant" visible)
                                   (msg "user" (string-append "RESULT:\n" result))))
                (1+ turn))))))))

;;; ------------------------------------------------------ interactive CLI

(define read-input
  ;; readline (history + line editing) when on a tty and the module exists;
  ;; otherwise plain line input — feature detection, not error hiding
  (or (and (isatty? (current-input-port))
           (false-if-exception
            (let* ((iface (resolve-interface '(ice-9 readline)))
                   (rl    (module-ref iface 'readline))
                   (hist  (module-ref iface 'add-history)))
              (lambda (prompt)
                (let ((line (rl prompt)))
                  (when (and (string? line)
                             (not (string-null? (string-trim-both line))))
                    (hist line))
                  line)))))
      (lambda (prompt)
        (display prompt) (force-output)
        (get-line (current-input-port)))))

(define (show-tools)
  (for-each
   (match-lambda
     ((name params doc proc)
      (format #t "  ~a~%      ~a~%"
              (tint "33" (format #f "(~a~{ ~a~})" name params)) doc)))
   (reverse *tools*)))

(define (show-help)
  (display "\
  <task>      run a task in the current conversation (context accumulates)
  /new        start a fresh conversation (re-probes the environment)
  /tools      list available tools, including scaffolded ones
  /env        show the current environment probe
  /scaffold   show the persisted scaffold file
  /help       this help
  /quit       exit (also: quit, exit, Ctrl-D); Ctrl-C aborts the running task
"))

(define (interactive)
  (sigaction SIGINT (lambda (sig) (throw 'interrupt)))
  (format #t "type a task, or /help for commands~%")
  (let loop ((messages (list (msg "system" (system-prompt)))))
    (let* ((line (read-input "\nagent> "))
           (cmd  (if (string? line) (string-trim-both line) line)))
      (cond
       ((or (eof-object? cmd) (member cmd '("quit" "exit" "/quit")))
        (format #t "bye~%"))
       ((string-null? cmd) (loop messages))
       ((string=? cmd "/help")   (show-help) (loop messages))
       ((string=? cmd "/tools")  (show-tools) (loop messages))
       ((string=? cmd "/env")    (format #t "~a~%" (probe-env)) (loop messages))
       ((string=? cmd "/scaffold")
        (if (file-exists? scaffold-file)
            (display (call-with-input-file scaffold-file get-string-all))
            (format #t "no scaffold file yet (~a)~%" scaffold-file))
        (loop messages))
       ((string=? cmd "/new")
        (format #t "~a~%" (tint "36" "conversation cleared"))
        (loop (list (msg "system" (system-prompt)))))
       ((string-prefix? "/" cmd)
        (format #t "unknown command ~a — try /help~%" cmd)
        (loop messages))
       (else
        ;; a failed or interrupted task must not kill the session; on
        ;; failure the conversation stays as it was before the task
        (loop (catch #t
                (lambda () (run-task messages cmd))
                (lambda (key . kargs)
                  (if (eq? key 'interrupt)
                      (format #t "~%~a~%" (tint "33" "interrupted — back to prompt"))
                      (format #t "~%~a~%"
                              (tint "31" (format #f "TASK FAILED ~a: ~s" key kargs))))
                  messages))))))))

;;; ----------------------------------------------------------- selftest

(define (selftest scratch-dir)
  (define fails 0)
  (define (check name ok)
    (format #t "~a  ~a~%" (if ok "PASS" "FAIL") name)
    (unless ok (set! fails (1+ fails))))
  (define (check-error name key thunk)
    ;; asserts the specific error key so an unrelated error (e.g. a typo
    ;; in the thunk) cannot count as a pass
    (check name (catch #t (lambda () (thunk) #f)
                       (lambda (k . _) (eq? k key)))))

  ;; JSON roundtrip
  (let ((v `(("s" . "he said \"hi\"\n\ttab")
             ("n" . 42) ("f" . 3.5) ("t" . #t) ("nil" . null)
             ("arr" . #(1 "two" #f #() ()))
             ("nested" . (("k" . #("v")))))))
    (check "json roundtrip" (equal? (json-parse (scm->json v)) v)))
  (check "json unicode escapes"
         (equal? (json-parse "\"caf\\u00e9 \\ud83d\\ude00\"")
                 (string #\c #\a #\f #\é #\space (integer->char #x1F600))))
  (check "json control-char escape roundtrip"
         (equal? (json-parse (scm->json (string (integer->char 1))))
                 (string (integer->char 1))))
  (check-error "json rejects garbage" 'misc-error
               (lambda () (json-parse "{oops}")))
  (check "jref" (equal? "x" (jref (json-parse "{\"a\":[{\"b\":\"x\"}]}") "a" 0 "b")))

  ;; SSE stream parsing (offline)
  (receive (k t) (sse-extract "data: {\"choices\":[{\"delta\":{\"content\":\"hi\"}}]}")
    (check "sse content delta" (and (eq? k 'content) (equal? t "hi"))))
  (receive (k t) (sse-extract "data: {\"choices\":[{\"delta\":{\"reasoning_content\":\"hm\"}}]}")
    (check "sse reasoning delta" (and (eq? k 'reasoning) (equal? t "hm"))))
  (receive (k t) (sse-extract "data: [DONE]")
    (check "sse done sentinel" (eq? k 'done)))
  (receive (k t) (sse-extract "")
    (check "sse blank line ignored" (not k)))
  (receive (k t) (sse-extract "data: {\"choices\":[{\"delta\":{\"content\":null},\"finish_reason\":\"stop\"}]}")
    (check "sse null content ignored" (not k)))
  (check-error "sse error payload surfaces" 'misc-error
               (lambda () (sse-extract "data: {\"error\":{\"message\":\"boom\"}}")))

  ;; s-expr extraction
  (check "extract: think + fences + prose"
         (equal? '(sh "ls -la")
                 (extract-sexpr
                  "<think>notes (with parens)</think>Sure! ```scheme\n(sh \"ls -la\")\n```")))
  (check "extract: prefers known tool over prose parens"
         (equal? '(read-file "a.txt")
                 (extract-sexpr "(as we said) then (read-file \"a.txt\")")))
  (check "extract: none" (not (extract-sexpr "no code here")))
  (check "strip-think: closed block stripped"
         (equal? "(sh \"ls\")" (strip-think "<think>hmm</think>(sh \"ls\")")))
  (check "strip-think: unterminated block fully dropped"
         (string-null? (strip-think "<think>(sh \"rm -rf /tmp/x\") maybe I should")))

  ;; dispatch + errors fed back, not hidden
  (check "dispatch unknown tool"
         (string-prefix? "ERROR" (dispatch '(frobnicate 1))))
  (check "dispatch rejects non-call"
         (string-prefix? "ERROR" (dispatch "just a string")))
  (check "truncate-str marks what it drops"
         (string-contains (truncate-str (make-string 50 #\x) 10) "[truncated 40 chars]"))
  (check "dispatch tool error surfaces"
         (string-prefix? "ERROR" (dispatch '(read-file "/nonexistent-xyz"))))

  ;; file tools
  (let ((f (string-append scratch-dir "/t.txt")))
    (dispatch `(write-file ,f "hello world"))
    (dispatch `(edit-file ,f "world" "scheme"))
    (check "write/edit/read-file"
           (equal? "hello scheme" (dispatch `(read-file ,f))))
    (check "edit-file surfaces missing-old error"
           (string-prefix? "ERROR" (dispatch `(edit-file ,f "absent" "x")))))

  ;; sh
  (check "sh captures output and exit code"
         (equal? "exit=3\nout\n" (dispatch '(sh "echo out; exit 3"))))
  (check "sh reports signal death as 128+N"
         (equal? "exit=143\n" (dispatch '(sh "kill -TERM $$"))))

  ;; eval-scm — the agent can introspect itself
  (check "eval-scm introspection"
         (string-contains (dispatch '(eval-scm (map car *tools*))) "new-tool"))

  ;; self-scaffolding: define, call, persist, reload
  (set! scaffold-file (string-append scratch-dir "/scaffold-test.scm"))
  (when (file-exists? scaffold-file) (delete-file scaffold-file))
  (dispatch '(new-tool (shout s) "Uppercase a string." (string-upcase s)))
  (check "new-tool immediately callable"
         (equal? "ABC" (dispatch '(shout "abc"))))
  (check "new-tool persisted as s-expr"
         (string-contains (call-with-input-file scaffold-file get-string-all)
                          "(new-tool (shout s)"))
  (set! *tools* (assq-remove! *tools* 'shout))
  (check "tool really gone before reload"      ; else the reload test proves nothing
         (string-prefix? "ERROR" (dispatch '(shout "ok"))))
  (load-scaffold!)
  (check "scaffold reload restores tool"
         (equal? "OK" (dispatch '(shout "ok"))))
  (check-error "new-tool rejects malformed form" 'misc-error
               (lambda () (install-tool! '(new-tool broken) #f)))

  ;; prompt generation from live registry
  (check "system prompt lists scaffolded tool"
         (string-contains (system-prompt) "(shout s)"))

  (format #t "~%~a~%" (if (zero? fails) "ALL TESTS PASSED"
                          (format #f "~a TEST(S) FAILED" fails)))
  (exit (if (zero? fails) 0 1)))

;;; --------------------------------------------------------------- main

(let ((args (cdr (command-line))))
  (cond
   ((and (pair? args) (string=? (car args) "--selftest"))
    (let ((d (or (getenv "AGENT_TEST_DIR")
                 ;; private per-run dir: shared /tmp files would make
                 ;; concurrent or stale runs interfere
                 (let ((d (format #f "/tmp/agent-selftest-~a" (getpid))))
                   (mkdir d #o700) d))))
      (selftest d)))
   (else
    (set! model (detect-model))
    (load-scaffold!)
    (format #t "agent.scm — model ~a @ ~a | ~a tools (~a scaffolded) | scaffold: ~a~%"
            model api-base (length *tools*) (length *scaffolded*) scaffold-file)
    (if (pair? args)
        (run-task (list (msg "system" (system-prompt))) (string-join args " "))
        (interactive)))))
