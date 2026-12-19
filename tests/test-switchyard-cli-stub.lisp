;;;; The real Switchyard notes provider against a stub `switchyard` executable.
;;;;
;;;;   sbcl --noinform --non-interactive --load tests/test-switchyard-cli-stub.lisp
;;;;
;;;; Run from the repository root after `make mock font`. The suite writes a small
;;;; Python program named `switchyard` into a temporary directory and puts that
;;;; directory first on PATH. The program keeps its notes as Markdown files in
;;;; the same directory and answers with the JSON, the error text and the exit
;;;; status of the real CLI. Workbench then runs with its default provider,
;;;; GENERIX.WORKBENCH::SWITCHYARD-NOTE-PROVIDER.
;;;;
;;;; Nothing here reaches a real Switchyard, the network or the user's notebook.
(require :asdf)
(require :sb-posix)
;; A private home, set before Generix loads, unless the caller gave one.
(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 (concatenate 'string (string-right-trim "/" caller) "/")
                 "/tmp/generix-test-switchyard-cli-stub/")))
  (ensure-directories-exist home)
  (sb-posix:setenv "HOME" home 1)
  (sb-posix:setenv "XDG_CONFIG_HOME" (concatenate 'string home ".config") 1)
  (sb-posix:setenv "XDG_CACHE_HOME" (concatenate 'string home ".cache") 1))
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.switchyard-cli-stub-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench) (#:ed #:generix.editor)))
(in-package #:generix.switchyard-cli-stub-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

;;; ---------------------------------------------------------------------------
;;; The stub. Its parser and its notes store follow switchyard/notes.py and
;;; switchyard/cli.py: the same options, the same records, `switchyard: ...` on
;;; standard error with status 2 for a refused request, and a traceback with
;;; status 1 for a note that does not exist.
;;; ---------------------------------------------------------------------------

(defparameter *stub-source* "#!/usr/bin/env python3
import argparse, hashlib, json, os, re, sys
from datetime import datetime, timezone
from pathlib import Path

HOME = Path(__file__).resolve().parent.parent
NOTES = HOME / 'notes'
NOTE_ID_RE = re.compile(r'^[a-z0-9][a-z0-9._-]{0,127}$')

class NoteConflictError(ValueError):
    pass

def revision(raw):
    return hashlib.sha256(raw).hexdigest()[:16]

def clean_id(note_id):
    raw = note_id.strip().lower()
    if raw.endswith('.md'):
        raw = raw[:-3]
    if not NOTE_ID_RE.fullmatch(raw) or '..' in raw:
        raise ValueError('Note ID must match [a-z0-9][a-z0-9._-]{0,127}')
    return raw

def slugify(value):
    slug = re.sub(r'[^a-z0-9._-]+', '-', value.strip().lower()).strip('-')
    slug = re.sub(r'-{2,}', '-', slug)[:80].strip('-')
    if not slug or not slug[0].isalnum():
        slug = 'note-' + datetime.now(timezone.utc).strftime('%Y%m%d-%H%M%S')
    return slug

def extract_title(note_id, text):
    for line in text.splitlines():
        stripped = line.strip()
        if not stripped:
            continue
        if stripped.startswith('#'):
            heading = stripped.lstrip('#').strip()
            if heading:
                return heading[:160]
        break
    return note_id.replace('-', ' ').replace('_', ' ').strip().capitalize() or note_id

def extract_snippet(text):
    skipped_title = False
    for line in text.splitlines():
        stripped = line.strip()
        if not stripped:
            continue
        if not skipped_title and stripped.startswith('#'):
            skipped_title = True
            continue
        cleaned = stripped.lstrip('#>-* ').strip()
        if cleaned:
            return cleaned[:160]
    return ''

def read_note(path, include_content):
    raw = path.read_bytes()
    text = raw.decode('utf-8', errors='replace')
    note_id = path.stem.lower()
    record = {
        'id': note_id,
        'filename': path.name,
        'title': extract_title(note_id, text),
        'snippet': extract_snippet(text),
        'size_bytes': len(raw),
        'updated_at': datetime.fromtimestamp(path.stat().st_mtime, timezone.utc).isoformat(),
        'revision': revision(raw),
    }
    if include_content:
        record['content'] = text
    return record

def path_for(note_id):
    return NOTES / (clean_id(note_id) + '.md')

def notes_list():
    rows = [(entry.stat().st_mtime, read_note(entry, False))
            for entry in NOTES.iterdir() if entry.name.endswith('.md') and entry.is_file()]
    rows.sort(key=lambda item: (-item[0], item[1]['id']))
    return {'notes_dir': str(NOTES), 'notes': [item[1] for item in rows]}

def notes_get(note_id):
    path = path_for(note_id)
    if not path.is_file() or (HOME / 'fail-show').exists():
        raise KeyError(f'Note not found: {note_id}')
    return read_note(path, True)

def notes_create(content, title, slug):
    body = content
    clean_title = title.strip() if isinstance(title, str) and title.strip() else None
    if clean_title and not body.lstrip().startswith('#'):
        body = f'# {clean_title}\\n\\n{body}' if body else f'# {clean_title}\\n\\n'
    if slug is not None and str(slug).strip():
        note_id = clean_id(slug)
        target = path_for(note_id)
        if target.exists():
            raise ValueError(f'Note already exists: {note_id}')
    else:
        seed = clean_title or extract_title('', body) or ''
        base = slugify(seed) if seed else 'note-' + datetime.now(timezone.utc).strftime('%Y%m%d-%H%M%S')
        note_id = base
        target = path_for(note_id)
        suffix = 2
        while target.exists():
            note_id = f'{base[:115]}-{suffix}'
            target = path_for(note_id)
            suffix += 1
    target.write_bytes(body.encode('utf-8'))
    return read_note(target, True)

def notes_update(note_id, content, expected_revision):
    path = path_for(note_id)
    if not path.is_file():
        raise KeyError(f'Note not found: {note_id}')
    current = read_note(path, True)
    if expected_revision is not None:
        if not expected_revision.strip():
            raise ValueError('expected_revision must be a nonempty string')
        if expected_revision.strip() != current['revision']:
            raise NoteConflictError('Note was modified elsewhere; reload the latest version or save as a copy.')
    raw = content.encode('utf-8')
    if revision(raw) == current['revision']:
        return current
    path.write_bytes(raw)
    return read_note(path, True)

def run(args, stdin):
    if args.command == 'artifact':
        return json.loads((HOME / 'artifacts.json').read_text(encoding='utf-8'))
    cmd = args.notes_command
    if cmd == 'list':
        return notes_list()
    if cmd == 'show':
        return notes_get(args.note_id)
    if cmd == 'new':
        content = ''
        if args.content == '-':
            content = stdin
        elif args.content is not None:
            content = args.content
        return notes_create(content, args.title, args.slug)
    if cmd == 'set':
        content = stdin if args.source == '-' else Path(args.source).read_text(encoding='utf-8')
        return notes_update(args.note_id, content, args.expected_revision)
    raise ValueError(f'Unknown notes command: {cmd!r}')

def main():
    argv = sys.argv[1:]
    stdin = sys.stdin.buffer.read().decode('utf-8')
    with open(HOME / 'calls.log', 'a', encoding='utf-8') as log:
        log.write('\\t'.join(re.sub(r'[\\t\\n]', ' ', arg) for arg in argv) + '\\n')
    count = len((HOME / 'calls.log').read_text(encoding='utf-8').splitlines())
    (HOME / f'stdin-{count}.txt').write_bytes(stdin.encode('utf-8'))
    if (HOME / 'offline').exists():
        # What the SSH forwarder prints when the authority cannot be reached.
        print('ssh: connect to host authority.invalid port 22: No route to host', file=sys.stderr)
        raise SystemExit(255)
    parser = argparse.ArgumentParser(prog='switchyard')
    commands = parser.add_subparsers(dest='command', required=True)
    notes = commands.add_parser('notes').add_subparsers(dest='notes_command', required=True)
    notes.add_parser('list')
    show = notes.add_parser('show')
    show.add_argument('note_id')
    show.add_argument('--raw', action='store_true')
    new = notes.add_parser('new')
    new.add_argument('--title', default=None)
    new.add_argument('--slug', default=None)
    new.add_argument('--content', default=None)
    update = notes.add_parser('set')
    update.add_argument('note_id')
    update.add_argument('source')
    update.add_argument('--expected-revision', default=None)
    artifact = commands.add_parser('artifact').add_subparsers(dest='artifact_command', required=True)
    artifact.add_parser('list')
    args = parser.parse_args(argv)
    try:
        result = run(args, stdin)
    except (ValueError, OSError) as error:
        print(f'switchyard: {error}', file=sys.stderr)
        raise SystemExit(2) from error
    print(json.dumps(result, indent=2))

main()
")

(defparameter *artifacts* "{
  \"artifacts\": [
    {\"id\": \"a1b2c3d4e5f60718\", \"title\": \"Launcher mockup\", \"project\": \"generix\",
     \"filename\": \"index.html\", \"content_type\": \"text/html\", \"size_bytes\": 2048,
     \"tags\": [\"mockup\"], \"created_at\": \"2026-12-01T10:00:00+00:00\"},
    {\"id\": \"0f1e2d3c4b5a6978\", \"title\": null, \"project\": \"\",
     \"filename\": \"report.html\", \"content_type\": \"text/html\", \"size_bytes\": 512,
     \"tags\": [], \"created_at\": \"2026-12-02T10:00:00+00:00\"}
  ],
  \"projects\": [\"generix\"],
  \"total_count\": 2,
  \"total_bytes\": 2560,
  \"max_artifact_bytes\": 10485760,
  \"max_total_bytes\": 1073741824
}
")

(defvar *stub-dir*)
(defun stub-file (name) (merge-pathnames name *stub-dir*))
(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)
(defun read-text (path) (uiop:read-file-string path :external-format :utf-8))

(defun server-text (id)
  "The Markdown the stub holds for the note ID, or NIL."
  (let ((path (stub-file (format nil "notes/~A.md" id))))
    (and (probe-file path) (read-text path))))
(defun other-client-writes (id text)
  "Change a note the way a second Switchyard client would."
  (write-text (stub-file (format nil "notes/~A.md" id)) text))
(defun set-fault (name on)
  (let ((path (stub-file name)))
    (if on (write-text path "") (when (probe-file path) (delete-file path)))))

(defun calls ()
  "Every stub invocation so far, oldest first, each a list of its arguments."
  (let ((path (stub-file "calls.log")))
    (when (probe-file path)
      (with-open-file (in path :external-format :utf-8)
        (loop for line = (read-line in nil) while line
              collect (uiop:split-string line :separator '(#\Tab)))))))
(defun call-count () (length (calls)))
(defun calls-since (mark) (nthcdr mark (calls)))
(defun count-calls (prefix &optional (mark 0))
  "How many invocations after the first MARK begin with the arguments PREFIX."
  (count-if (lambda (call) (and (>= (length call) (length prefix))
                                (equal prefix (subseq call 0 (length prefix)))))
            (calls-since mark)))
(defun stdin-of-call (n)
  "What invocation N, counted from 1, read from standard input."
  (read-text (stub-file (format nil "stdin-~D.txt" n))))

(defun install-stub ()
  (let ((program (stub-file "bin/switchyard")))
    (write-text program *stub-source*)
    (sb-posix:chmod (sb-ext:native-namestring program) #o755)
    (write-text (stub-file "artifacts.json") *artifacts*)
    (write-text (stub-file "notes/remote.md") (format nil "# Remote page~%~%First line λ.~%"))
    (write-text (stub-file "notes/plan.md") (format nil "# Plan~%~%- step one~%"))
    (sb-posix:setenv "PATH"
                     (format nil "~A:~A" (string-right-trim "/" (sb-ext:native-namestring (stub-file "bin/")))
                             (sb-posix:getenv "PATH"))
                     1)
    ;; Stop here unless the name resolves to the stub. Nothing below may run
    ;; the Switchyard installed on this machine.
    (let ((found (string-trim '(#\Newline #\Space)
                              (uiop:run-program '("sh" "-c" "command -v switchyard") :output :string))))
      (unless (equal found (sb-ext:native-namestring program))
        (error "PATH resolves switchyard to ~A, not to the stub ~A" found program)))))

;;; ---------------------------------------------------------------------------
;;; The provider called directly
;;; ---------------------------------------------------------------------------

(defun provider (&rest arguments) (apply wb:*switchyard-notes-provider* arguments))
(defun provider-error (&rest arguments)
  "The text of the error the provider signals for ARGUMENTS, or NIL when it returns."
  (handler-case (progn (apply #'provider arguments) nil)
    (error (condition) (princ-to-string condition))))

(defun provider-tests ()
  (check "Workbench is running its default provider, the real CLI client"
    (eq wb:*switchyard-notes-provider* 'wb::switchyard-note-provider))
  (let* ((pages (provider :list))
         (notes (remove-if-not (lambda (page) (eq :switchyard (wb:page-kind page))) pages))
         (artifacts (remove-if-not (lambda (page) (eq :artifact (wb:page-kind page))) pages))
         (remote (find "remote" notes :key #'wb:page-id :test #'equal))
         (plan (find "plan" notes :key #'wb:page-id :test #'equal)))
    (check "Listing runs `notes list` and `artifact list`, once each and nothing else"
      (equal '(("notes" "list") ("artifact" "list")) (calls)))
    (check "The {\"notes\": [...]} object becomes one page per note with id, title, revision and snippet"
      (and (= 2 (length notes)) remote plan
           (equal "Remote page" (wb:page-title remote)) (equal "Plan" (wb:page-title plan))
           (= 16 (length (wb:page-revision remote))) (every #'alphanumericp (wb:page-revision remote))
           (string/= (wb:page-revision remote) (wb:page-revision plan))
           (equal "First line λ." (wb:page-description remote))
           (equal "step one" (wb:page-description plan))))
    (check "The {\"artifacts\": [...]} object becomes artifact pages; a null title falls back to the id"
      (and (= 2 (length artifacts))
           (equal '("Launcher mockup" "0f1e2d3c4b5a6978") (mapcar #'wb:page-title artifacts))
           (equal '("index.html" "report.html") (mapcar #'wb:page-description artifacts))
           (notany #'wb:page-revision artifacts)))
    (multiple-value-bind (content revision) (provider :read :id "remote")
      (check "`notes show remote` returns the UTF-8 Markdown and the revision the listing gave"
        (and (equal (server-text "remote") content) (equal (wb:page-revision remote) revision)
             (equal '("notes" "show" "remote") (car (last (calls)))))))
    ;; A title that begins with a dash.
    (let* ((text (format nil "# -dash-title~%~%body~%"))
           (page (provider :publish :title "-dash-title" :content text)))
      (check "A new note titled -dash-title is sent as --title=-dash-title with its text on standard input"
        (and (equal '("notes" "new" "--title=-dash-title" "--content" "-") (car (last (calls))))
             (equal text (stdin-of-call (call-count)))))
      (check "Switchyard created that note: slug dash-title, the title and the exact text"
        (and (equal "dash-title" (wb:page-id page)) (equal "-dash-title" (wb:page-title page))
             (equal text (server-text "dash-title")) (= 16 (length (wb:page-revision page))))))
    (check "The stub is as strict as the real parser: a separate --title -dash-title is refused"
      (multiple-value-bind (output problem status)
          (uiop:run-program '("switchyard" "notes" "new" "--title" "-dash-title" "--content" "-")
                            :input '("x") :output :string :error-output :string :ignore-error-status t)
        (declare (ignore output))
        (and (= 2 status) (search "expected one argument" problem) (null (server-text "dash-title-2")))))
    ;; Updates.
    (let* ((base (wb:page-revision remote))
           (text (format nil "# Remote page~%~%Second line λ.~%"))
           (page (provider :publish :id "remote" :title "Remote page" :content text :revision base)))
      (check "An update is `notes set remote - --expected-revision REV` with the text on standard input"
        (and (equal (list "notes" "set" "remote" "-" "--expected-revision" base) (car (last (calls))))
             (equal text (stdin-of-call (call-count)))))
      (check "A matching revision is accepted and the reply carries the next revision"
        (and (equal text (server-text "remote")) (equal "remote" (wb:page-id page))
             (= 16 (length (wb:page-revision page))) (string/= base (wb:page-revision page))))
      (let ((problem (provider-error :publish :id "remote" :title "Remote page"
                                              :content "# Remote page" :revision base)))
        (check "A stale revision is refused with the real wording and the note is left alone"
          (and problem (search "status 2" problem)
               (search "Note was modified elsewhere; reload the latest version" problem)
               (equal text (server-text "remote"))))
        (check "Workbench reads that wording as a conflict"
          (and problem (wb::conflict-message-p problem))))
      (let ((page (provider :publish :id "remote" :title "Remote page"
                                     :content (format nil "# Remote page~%~%Forced.~%"))))
        (check "An update without a base revision sends no --expected-revision and overwrites"
          (and (equal '("notes" "set" "remote" "-") (car (last (calls))))
               (equal (format nil "# Remote page~%~%Forced.~%") (server-text "remote"))
               (wb:page-revision page)))))
    (let ((problem (provider-error :read :id "no-such-note")))
      (check "A note that does not exist is an error, and not a conflict"
        (and problem (search "status 1" problem) (not (wb::conflict-message-p problem)))))
    (set-fault "offline" t)
    (let ((problem (provider-error :list)))
      (check "An unreachable Switchyard is an error, and not a conflict"
        (and problem (search "status 255" problem) (not (wb::conflict-message-p problem)))))
    (set-fault "offline" nil)))

;;; ---------------------------------------------------------------------------
;;; The notebook in a Workbench window, on the mock HAL
;;; ---------------------------------------------------------------------------

(defvar *session*)
(defvar *app*)
(defvar *win*)
(defvar *now* 0 "Milliseconds on the injected notes clock.")

(defun pump (&optional (n 1)) (dotimes (i n) (session-step *session* :timeout-ms 0)))
(defun at (x y)
  (let ((root (ui-app-root *app*)) (entry (window-entry *win*)))
    (hal-inject-pointer-motion (session-backend *session*)
      (coerce (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)) 'single-float)
      (coerce (+ y (surface-entry-y entry) (generix.ui::root-origin-y root)) 'single-float))
    (pump)))
(defun press (button state)
  (hal-inject-pointer-button (session-backend *session*) button state 0)
  (pump))
(defun click (node)
  (at (+ (ui-x node) 5) (+ (ui-y node) 6)) (press 272 1) (press 272 0))
(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container) (loop for kid in (ui-children node) thereis (find-id id kid)))))
(defun note-view () (find-id :note-view))
(defun note-buffer () (wb:code-buffer (note-view)))
(defun sync-label () (ui-label-text (find-id :note-status)))
(defun note-row (title)
  (or (find title (ui-children (find-id :note-pages)) :key #'ui-label-text :test #'string=)
      (error "No row named ~A" title)))
(defun row-titles () (mapcar #'ui-label-text (ui-children (find-id :note-pages))))

(defun wait-for-notes ()
  "Let the background worker finish and the UI thread read its replies."
  (loop repeat 20000 do (pump)
        unless (wb::notes-busy-p *app*) return (progn (pump 2) t)
        do (sleep .001)
        finally (error "The notes worker did not finish")))
(defun open-note (title) (click (note-row title)) (pump) (wait-for-notes))
(defun edit-note (text)
  "Replace the text of the note on screen, as typing would."
  (ed:buffer-replace-text (note-buffer) text)
  (wb::edited (note-view))
  (pump))
(defun entry-of (id)
  (find id (wb::note-entries (wb::notes-model *app*)) :test #'equal
        :key (lambda (entry) (wb:page-id (wb::entry-page entry)))))
(defun let-ten-seconds-pass ()
  "Move the notes clock past the idle wait, so the next frame starts the sync."
  (incf *now* wb:*notes-idle-sync-ms*)
  (pump)
  (wait-for-notes))
(defun outbox-files () (directory (merge-pathnames "*.note" wb:*notes-outbox-dir*)))
(defun journal-state (path)
  (with-open-file (in path :external-format :utf-8) (read-line in)))

(defun listing-tests ()
  (let ((mark (call-count)))
    (invoke-command 'wb:open-workbench-notes nil)
    (wait-for-notes)
    (check "Opening Notes lists one local page, three Switchyard notes and two artifacts"
      (and (eq :notes (wb:workbench-mode *app*)) (equal "Synced" (sync-label))
           (= 6 (length (ui-rows (find-id :note-pages))))
           (subsetp '("Remote page" "Plan" "-dash-title" "Launcher mockup") (row-titles) :test #'string=)))
    (check "The listing took two CLI invocations and read no note ahead"
      (and (equal '(("notes" "list") ("artifact" "list")) (calls-since mark))
           (zerop (count-calls '("notes" "show") mark))))))

(defun cache-tests ()
  (let ((mark (call-count))
        (cache (wb::note-cache-path "plan")))
    (check "Nothing is cached for a note that was never opened" (not (probe-file cache)))
    (open-note "Plan")
    (let ((revision (wb::entry-revision (entry-of "plan"))))
      (check "Clicking a note fetches it with one `notes show plan`"
        (and (equal '(("notes" "show" "plan")) (calls-since mark))
             (equal (server-text "plan") (ed:buffer-text (note-buffer)))))
      (check "The fetch writes the disk cache under the note's id and revision"
        (and (probe-file cache) (uiop:subpathp cache wb::*notes-cache-dir*)
             (equal (server-text "plan") (wb::read-cached-note "plan" revision))
             (null (wb::read-cached-note "plan" "0000000000000000"))))
      ;; A notebook opened again starts with no note in memory.
      (wb::close-notes *app*)
      (check "Closing the notebook drops its model and keeps the cache file"
        (and (null (wb::notes-model *app*)) (probe-file cache)))
      (wb::open-notes *app*)
      (wait-for-notes)
      (setf mark (call-count))
      (open-note "Plan")
      (check "Opening the cached note again shows it with 0 CLI invocations"
        (and (zerop (length (calls-since mark)))
             (equal (server-text "plan") (ed:buffer-text (note-buffer)))
             (equal revision (wb::entry-revision (entry-of "plan")))))
      ;; Simulate a bad cache hit with the right ID and revision.
      (wb::close-notes *app*)
      (wb::write-cached-note "plan" revision "stale")
      (wb::open-notes *app*) (wait-for-notes)
      (open-note "Plan")
      (let ((buffer (note-buffer)) (entry (entry-of "plan")))
        (check "The matching revision really was served from cache" (equal "stale" (ed:buffer-text buffer)))
        (other-client-writes "added" "# Newly listed")
        (setf mark (call-count))
        (click (find-id :reload-notes)) (wait-for-notes)
        (check "Reload lists Switchyard and fetches only the open note, repairing both caches"
          (and (equal '(("notes" "list") ("artifact" "list") ("notes" "show" "plan")) (calls-since mark))
               (note-row "Newly listed") (eq buffer (note-buffer))
               (equal (server-text "plan") (ed:buffer-text buffer))
               (equal (server-text "plan") (wb::entry-content entry))
               (equal (server-text "plan") (wb::read-cached-note "plan" revision))
               (not (wb::entry-dirty-p entry)) (not (ed:buffer-modified-p buffer))))
        (let ((old (ed:buffer-text buffer)))
          (other-client-writes "plan" "# Revised plan")
          (let ((new (nth-value 1 (provider :read :id "plan"))))
            (wb::write-cached-note "plan" new "bad replacement")
            (set-fault "fail-show" t)
            (unwind-protect (progn (click (find-id :reload-notes)) (wait-for-notes))
              (set-fault "fail-show" nil))
            (check "A failed Reload keeps the original text and base even on a newer cache hit"
              (and (equal old (ed:buffer-text buffer)) (equal revision (wb::entry-revision entry))
                   (uiop:string-prefix-p "Offline" (sync-label))))
            (click (find-id :reload-notes)) (wait-for-notes)
            (check "Reload adopts the server revision, title and text in the same buffer"
              (and (eq buffer (note-buffer)) (equal new (wb::entry-revision entry))
                   (equal new (wb:page-revision (wb::entry-page entry)))
                   (equal "Revised plan" (ed:buffer-name buffer))
                   (equal "# Revised plan" (ed:buffer-text buffer))
                   (equal "# Revised plan" (wb::read-cached-note "plan" new))
                   (equal "Synced" (sync-label)))))))
      ;; Reopen with the cached revision in memory but no note selected.
      (wb::close-notes *app*)
      (wb::open-notes *app*)
      (wait-for-notes)
      (other-client-writes "plan" (format nil "# Plan~%~%- step one~%- step two~%"))
      (setf mark (call-count))
      (click (find-id :reload-notes)) (wait-for-notes)
      (check "Reload without an open note refreshes the list and drops stale unopened content"
        (and (equal '(("notes" "list") ("artifact" "list")) (calls-since mark))
             (null (wb::entry-content (entry-of "plan")))))
      (setf mark (call-count))
      (open-note "Plan")
      (check "A note changed on Switchyard misses the cache and is fetched once"
        (and (equal '(("notes" "show" "plan")) (calls-since mark))
             (search "step two" (ed:buffer-text (note-buffer)))
             (string/= revision (wb::entry-revision (entry-of "plan"))))))))

(defun new-note-tests ()
  (let ((mark (call-count))
        (text (format nil "# -dash~%~%made in Workbench~%")))
    (click (find-id :new-note)) (pump)
    (edit-note text)
    (check "A draft is local: no CLI invocation before the idle wait ends"
      (and (zerop (length (calls-since mark))) (= 1 (length (outbox-files)))))
    (let-ten-seconds-pass)
    (check "The draft is created with `notes new --title=-dash --content -`, titled by its heading"
      (and (equal '(("notes" "new" "--title=-dash" "--content" "-")) (calls-since mark))
           (equal text (stdin-of-call (call-count)))
           (equal text (server-text "dash"))))
    (let ((entry (find (note-buffer) (wb::open-entries (wb::notes-model *app*)) :key #'wb::entry-buffer)))
      (check "Workbench adopts the id and revision from the reply and returns to Synced"
        (and entry (equal "dash" (wb:page-id (wb::entry-page entry)))
             (= 16 (length (wb::entry-revision entry))) (not (wb::entry-dirty-p entry))
             (equal "Synced" (sync-label)) (null (outbox-files))
             (equal "-dash" (ed:buffer-name (note-buffer)))))
      (let ((base (wb::entry-revision entry))
            (next (concatenate 'string text "more" (string #\Newline))))
        (setf mark (call-count))
        (edit-note next)
        (let-ten-seconds-pass)
        (check "Its next edit updates that note with the revision the create returned"
          (and (equal (list (list "notes" "set" "dash" "-" "--expected-revision" base)) (calls-since mark))
               (equal next (server-text "dash")) (null (server-text "dash-2"))))))))

(defun conflict-tests ()
  (open-note "Remote page")
  (let* ((entry (entry-of "remote"))
         (base (wb::entry-revision entry))
         (mine (concatenate 'string (ed:buffer-text (note-buffer)) "mine" (string #\Newline)))
         (mark (call-count)))
    ;; The revision matches.
    (edit-note mine)
    (let-ten-seconds-pass)
    (check "Ten idle seconds send the edit with the revision that was read, and it is accepted"
      (and (equal (list (list "notes" "set" "remote" "-" "--expected-revision" base)) (calls-since mark))
           (equal mine (server-text "remote")) (string/= base (wb::entry-revision entry))
           (not (wb::entry-dirty-p entry)) (equal "Synced" (sync-label)) (null (outbox-files))))
    ;; Somebody else saves the note first.
    (let ((theirs (format nil "# Remote page~%~%Edited on another machine.~%"))
          (ours (concatenate 'string mine "again" (string #\Newline)))
          (stale (wb::entry-revision entry)))
      (other-client-writes "remote" theirs)
      (setf mark (call-count))
      (edit-note ours)
      (let-ten-seconds-pass)
      (check "Switchyard refuses the stale revision and the other copy stays on the server"
        (and (= 1 (count-calls (list "notes" "set" "remote" "-" "--expected-revision" stale) mark))
             (equal theirs (server-text "remote"))))
      (check "Workbench reports a conflict, keeps this copy and does not call it offline"
        (and (wb::entry-conflict-p entry) (wb::entry-dirty-p entry)
             (uiop:string-prefix-p "Conflict" (sync-label))
             (not (wb::notes-offline-p (wb::notes-model *app*)))
             (null (wb::entry-retry-ms entry))
             (equal ours (ed:buffer-text (note-buffer)))))
      (check "The conflict is journalled as a conflict with this copy's text"
        (and (= 1 (length (outbox-files)))
             (equal "conflict" (journal-state (first (outbox-files))))
             (search ours (read-text (first (outbox-files))))))
      (let ((after (call-count)))
        (dotimes (i 12)
          (incf *now* wb:*notes-max-sync-ms*)
          (pump 4))
        (wait-for-notes)
        (check "Two hours later no retry was sent: a conflict waits for the user"
          (and (= after (call-count)) (wb::entry-conflict-p entry) (equal theirs (server-text "remote")))))
      (setf mark (call-count))
      (click (find-id :sync-now))
      (wait-for-notes)
      (check "[SYNC NOW] leaves the conflict alone"
        (and (zerop (count-calls '("notes" "set" "remote" "-") mark))
             (equal theirs (server-text "remote")) (wb::entry-conflict-p entry)))
      (click (find-id :resolve-note)) (wait-for-notes)
      (let ((revision (wb::entry-reviewed-revision entry))
            (newer (format nil "# Remote page~%~%Yet another edit.~%")))
        (check "Review shows an unattached copy of the remote revision"
          (and revision (eq :code (wb:workbench-mode *app*))
               (equal theirs (ed:buffer-text (wb:code-buffer (wb:workbench-code *app*))))))
        (other-client-writes "remote" newer)
        (click (find-id :rail-notes)) (pump)
        (click (find-id :resolve-note)) (wait-for-notes)
        (check "Another writer after review requires a second review"
          (and (= 1 (count-calls (list "notes" "set" "remote" "-" "--expected-revision" revision) mark))
               (equal newer (server-text "remote")) (wb::entry-conflict-p entry)
               (null (wb::entry-reviewed-revision entry)))))
      (setf mark (call-count))
      (click (find-id :resolve-note)) (wait-for-notes)
      (click (find-id :rail-notes)) (pump)
      (click (find-id :resolve-note)) (wait-for-notes)
      (check "[KEEP MINE] sends this copy with the reviewed revision"
        (and (= 1 (count-calls '("notes" "set" "remote" "-" "--expected-revision") mark))
             (equal ours (server-text "remote")) (not (wb::entry-conflict-p entry))
             (not (wb::entry-dirty-p entry)) (equal "Synced" (sync-label)) (null (outbox-files)))))
    ;; The same refusal when the note cannot be read back: only the wording is left.
    (open-note "Plan")
    (let* ((entry (entry-of "plan"))
           (theirs (format nil "# Plan~%~%Rewritten elsewhere.~%"))
           (ours (concatenate 'string (ed:buffer-text (note-buffer)) "- step three" (string #\Newline))))
      (other-client-writes "plan" theirs)
      (set-fault "fail-show" t)
      (setf mark (call-count))
      (edit-note ours)
      (let-ten-seconds-pass)
      (set-fault "fail-show" nil)
      (check "With the read-back failing, the real conflict wording alone marks the conflict"
        (and (= 1 (count-calls '("notes" "set" "plan" "-" "--expected-revision") mark))
             (= 1 (count-calls '("notes" "show" "plan") mark))
             (wb::entry-conflict-p entry) (null (wb::entry-retry-ms entry))
             (uiop:string-prefix-p "Conflict" (sync-label))
             (equal theirs (server-text "plan"))))
      (let ((after (call-count)))
        (dotimes (i 12)
          (incf *now* wb:*notes-max-sync-ms*)
          (pump 4))
        (check "That conflict is not retried on a timer either" (= after (call-count))))
      (click (find-id :sync-now))
      (wait-for-notes)
      (check "A failed read never permits an unchecked replacement"
        (and (equal theirs (server-text "plan")) (wb::entry-dirty-p entry)))
      (click (find-id :resolve-note)) (wait-for-notes)
      (click (find-id :rail-notes)) (pump)
      (click (find-id :resolve-note)) (wait-for-notes)
      (check "Review works again after the read failure clears"
        (and (equal ours (server-text "plan")) (not (wb::entry-dirty-p entry)) (null (outbox-files)))))))

(defun outbox-tests ()
  (open-note "Plan")
  (let* ((base (wb::entry-revision (entry-of "plan")))
         (before (server-text "plan"))
         (text (format nil "# Plan~%~%written offline λ~%~%"))
         (mark (call-count)))
    (set-fault "offline" t)
    (edit-note text)
    (check "An edit is in the outbox before any request is made"
      (and (= 1 (length (outbox-files))) (= mark (call-count))
           (equal "pending" (journal-state (first (outbox-files))))))
    (let ((start (get-internal-real-time)))
      (wb::close-notes *app*)
      (check "Closing the notebook while Switchyard is unreachable returns within its two-second limit"
        (< (- (get-internal-real-time) start) (* 4 internal-time-units-per-second))))
    (check "The close tried to send the edit, kept the journal and left the server untouched"
      (and (null (wb::notes-model *app*))
           (plusp (count-calls (list "notes" "set" "plan" "-" "--expected-revision" base) mark))
           (= 1 (length (outbox-files))) (equal "pending" (journal-state (first (outbox-files))))
           (equal before (server-text "plan"))))
    ;; A later session, still offline.
    (wb::open-notes *app*)
    (wait-for-notes)
    (let ((entry (find-if #'wb::entry-journal (wb::open-entries (wb::notes-model *app*)))))
      (check "Reopening offline restores the unsent note: same text, same base revision, still unsent"
        (and entry (wb::entry-dirty-p entry) (not (wb::entry-conflict-p entry))
             (equal base (wb::entry-revision entry)) (equal "plan" (wb:page-id (wb::entry-page entry)))
             (equal text (ed:buffer-text (wb::entry-buffer entry)))
             (equal before (server-text "plan"))))
      (check "An unreachable Switchyard is reported as offline, and not as a conflict"
        (and (wb::notes-offline-p (wb::notes-model *app*))
             (uiop:string-prefix-p "Offline" (sync-label))))
      ;; Back online.
      (set-fault "offline" nil)
      (setf mark (call-count))
      (wb::sync-entry-now *app* entry)
      (wait-for-notes)
      (check "Back online, the recovered edit is sent against its pinned revision and the outbox empties"
        (and (= 1 (count-calls (list "notes" "set" "plan" "-" "--expected-revision" base) mark))
             (equal text (server-text "plan")) (not (wb::entry-dirty-p entry)) (null (outbox-files))))))
  ;; Closing while Switchyard can be reached.
  (wb::refresh-notes *app*)
  (wait-for-notes)
  (open-note "Remote page")
  (let ((text (concatenate 'string (ed:buffer-text (note-buffer)) "last words" (string #\Newline)))
        (mark (call-count)))
    (edit-note text)
    (check "The last edit is unsent and journalled when the notebook closes"
      (and (= 1 (length (outbox-files))) (= mark (call-count))))
    (wb::close-notes *app*)
    (check "Closing the notebook sends the unsent edit and retires its journal"
      (and (null (wb::notes-model *app*)) (equal text (server-text "remote"))
           (= 1 (count-calls '("notes" "set" "remote" "-" "--expected-revision") mark))
           (null (outbox-files))))))

(defun notebook-tests ()
  (let ((*session* (make-workspace-session :library "build/libhal_mock.so"
                                           :headless-p t :nested-p nil :width 1280 :height 800
                                           :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (progn
           (pump 4)
           (invoke-command 'open-workbench nil)
           (let* ((*win* (session-workbench-win *session*)) (*app* (native-window-app *win*)))
             (check "The Workbench opened on the mock HAL" (typep *app* 'wb:workbench-app))
             (pump 4)
             (listing-tests)
             (cache-tests)
             (new-note-tests)
             (conflict-tests)
             (outbox-tests)
             (when (wb::notes-model *app*) (wb::close-notes *app*))))
      (destroy-desktop-session *session*))))

(with-checks ("Switchyard CLI stub")
  (with-temp-dir (dir "switchyard-cli-stub-")
    (let* ((*stub-dir* dir)
           (old-path (sb-posix:getenv "PATH"))
           (wb:*notes-dir* (merge-pathnames "notebook/" dir))
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" dir))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" dir))
           (wb:*notes-clock-fn* (lambda () *now*))
           ;; The Switchyard desk polls the same CLI. Keep it out of the count.
           (generix.switchyard-app::*next-poll* most-positive-fixnum))
      (assert (not (uiop:subpathp dir (merge-pathnames "Documents/" (user-homedir-pathname)))))
      (unwind-protect
           (progn
             (install-stub)
             (write-text (merge-pathnames "Memory/Start.md" wb:*notes-dir*) "# First steps")
             (provider-tests)
             (notebook-tests)
             (check "Every invocation was a notes or artifact command of the stub"
               (every (lambda (call) (member (first call) '("notes" "artifact") :test #'equal)) (calls))))
        (sb-posix:setenv "PATH" old-path 1)))))
