(require "helix/components.scm")
(require "helix/misc.scm")
(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/ext.scm")
(require (prefix-in helix. "helix/commands.scm"))
(require (prefix-in ghosterm. "ghosterm/ghosterm.scm"))
(require "notify/notify.scm")
(require "glyph/glyph.scm")

(define (forest-info msg)
  (notify msg #:title "forest.hx"))

(define (forest-error msg)
  (notify msg #:severity 'error #:title "forest.hx"))

(define *forest-width* 32) ;
(define *forest-min-width* 16)
(define *forest-max-width* 60)
(define *forest-search-height* 3)
(define *forest-search-prompt* "> ")
(define *forest-side* 'left) ; left or right set with forest-configure!

(define *forest-ignore-set*
  (hashset ".git" "target" ".direnv" "node_modules" "__pycache__" ".hg"))

;; dotfiles are shown by default; git-ignored entries are still hidden
(define *forest-show-hidden* #t)
(define *forest-show-git-ignored* #f)
(define *forest-git-ignored-set* (hashset))

(define (forest-dotfile? name)
  (and (> (string-length name) 0) (char=? (string-ref name 0) #\.)))

(define (forest-git-repo? dir)
  (let ([proc (~> (command "git" (list "-C" dir "rev-parse" "--is-inside-work-tree"))
                  with-stdout-piped
                  with-stderr-piped
                  spawn-process)])
    (and (Ok? proc)
         (string=? (trim (read-port-to-string (child-stdout (Ok->value proc)))) "true"))))

;; recomputes the set of workspace-relative paths git considers ignored
(define (forest-scan-git-ignored! root)
  (set! *forest-git-ignored-set*
        (with-handler
          (lambda (_) (hashset))
          (if (not (forest-git-repo? root))
              (hashset)
              (let ([proc (~> (command "git" (list "-C" root "status" "--porcelain" "--ignored=matching"))
                              with-stdout-piped
                              with-stderr-piped
                              spawn-process)])
                (if (Ok? proc)
                    (let* ([output (read-port-to-string (child-stdout (Ok->value proc)))]
                           [lines (filter (lambda (l) (> (string-length l) 0)) (split-many output "\n"))])
                      (apply hashset
                             (filter (lambda (x) x)
                                     (map (lambda (line)
                                            (and (>= (string-length line) 3)
                                                 (string=? (substring line 0 2) "!!")
                                                 (trim-end-matches
                                                  (trim (substring line 3 (string-length line)))
                                                  (path-separator))))
                                          lines))))
                    (hashset)))))))

(define *forest-active* #f)
(define *forest-focused* #f)
(define *forest-tree* '())
(define *forest-cursor* 0)
(define *forest-window-start* 0)
(define *forest-visible-height* 30)
(define *forest-last-visible-height* #f)
(define *forest-directories* (hash))
(define *forest-query* "")
(define *forest-all-entries* '())
;; basename -> (listof relative-path), built once per scan so search
;; doesn't recompute it on every keystroke
(define *forest-basename-index* (hash))
(define *forest-unique-basenames* '())
(define *forest-search-results* '())
(define *forest-search-tree* '()) ; matched files/dirs + their ancestor dirs, tree-shaped
(define *forest-typing?* #f)
(define *forest-pending-g?* #f) ; tracks the first g of a gg chord
(define *forest-clipboard-path* #f) ; path yanked/cut, or #f when empty
(define *forest-clipboard-mode* #f) ; 'copy or 'cut

(provide forest-open)
(provide forest-configure!)
(provide forest-set-style!)
(provide forest-switch-to-editor!)
(provide forest-unfocus!)

;;@doc
;; Set whic side the file tree renders on
(define (forest-configure! side)
  (set! *forest-side* side)
  void)

(define *forest-style* 'snacks)

;;@doc
;; Pick which explorer UI forest-open uses: 'snacks or 'mini
(define (forest-set-style! style)
  (set! *forest-style* style)
  void)

(define (forest-take lst n)
  (if (or (null? lst) (<= n 0)) '() (cons (car lst) (forest-take (cdr lst) (- n 1)))))

(define (forest-drop lst n)
  (if (or (null? lst) (<= n 0)) lst (forest-drop (cdr lst) (- n 1))))

(define (forest-truncate s max-w)
  (if (<= (string-length s) max-w)
      s
      (string-append (substring s 0 (max 0 (- max-w 1))) "…")))

(define (forest-repeat-str s n)
  (if (<= n 0) "" (string-append s (forest-repeat-str s (- n 1)))))

;; true only for colors with actual rgb components; indexed/ANSI-named
;; colors have no r/g/b to read, so Color-red et al. return #f on them
;; instead of erroring
(define (forest-rgb-color? c) (and c (number? (Color-red c))))

;; blends `from` toward `to` by pct% (0-100)
(define (forest-blend-color from to pct)
  (Color/rgb (+ (Color-red from) (quotient (* (- (Color-red to) (Color-red from)) pct) 100))
             (+ (Color-green from) (quotient (* (- (Color-green to) (Color-green from)) pct) 100))
             (+ (Color-blue from) (quotient (* (- (Color-blue to) (Color-blue from)) pct) 100))))

;; a background 3% off of ui.background: lighter if the theme is dark,
;; darker if the theme is light (Material's elevation convention), so the
;; panel reads as visually distinct from the editor in either case.
;; Falls back to plain ui.background if its color isn't a real rgb value
(define (forest-panel-bg-style)
  (define base (theme-scope-ref "ui.background"))
  (define c (style->bg base))
  (if (forest-rgb-color? c)
      (let* ([luma (quotient (+ (* (Color-red c) 299) (* (Color-green c) 587) (* (Color-blue c) 114)) 1000)]
             [pole (if (< luma 128) (Color/rgb 255 255 255) (Color/rgb 0 0 0))])
        (style-bg base (forest-blend-color c pole 3)))
      base))

;; matches whatever color the active theme uses for tree-sitter's
;; "namespace" highlight (e.g. the `main` in Go's `package main`), so
;; directories look consistent with the theme's own syntax coloring
;; instead of a color picked by this plugin. Falls back to a fixed rgb
;; blue if that scope isn't a real rgb color in the current theme
(define (forest-dir-color)
  (define c (style->fg (theme-scope-ref "namespace")))
  (if (forest-rgb-color? c) c (Color/rgb 97 175 239)))

;; fades just a style's background toward ref-bg by pct%, leaving its
;; foreground untouched - used to mute the highlight bar (not the text on
;; top of it) once focus has moved to the editor
(define (forest-dim-bg style ref-bg pct)
  (define bg (style->bg style))
  (if (and (forest-rgb-color? bg) (forest-rgb-color? ref-bg))
      (style-bg style (forest-blend-color bg ref-bg pct))
      style))

;; make-block has no title support, so this renders a rounded box and then
;; writes the title by hand over the top border (corner + one dash stay
;; untouched); shared by the search box, the create/rename/delete modal, etc.
(define (forest-render-titled-box! frame x0 y0 w h box-style border-style title title-style)
  (block/render frame (area x0 y0 w h) (make-block box-style border-style "all" "rounded"))
  (when (and title (> (string-length title) 0))
    (define text (string-append " " title " "))
    (define max-w (max 0 (- w 4)))
    (when (> max-w 0)
      (frame-set-string! frame (+ x0 2) y0 (forest-truncate text max-w) title-style))))

;; strips the workspace prefix so prompts show a short path instead of the full one
(define (forest-relpath path)
  (define prefix (string-append (helix-find-workspace) (path-separator)))
  (if (and (>= (string-length path) (string-length prefix))
           (equal? (substring path 0 (string-length prefix)) prefix))
      (substring path (string-length prefix) (string-length path))
      path))

(define (forest-git-ignored? path)
  (hashset-contains? *forest-git-ignored-set* (forest-relpath path)))

(define (forest-searching?) (not (equal? *forest-query* "")))

;; dirs before files, alphabetic oder
(define (forest-sort-entries lst)
  (define dirs (sort (filter is-dir? lst) string<?))
  (define files (sort (filter (lambda (p) (not (is-dir? p))) lst) string<?))
  (append dirs files))

(define (forest-dir-marker path)
  (if (hash-contains? *forest-directories* path)
      (if (hash-try-get *forest-directories* path) "▶ " "▼ ")
      "▶ "))

(define (forest-build-tree!)
  (define result '())
  (define (walk path depth)
    (define name (file-name path))
    (unless (or (hashset-contains? *forest-ignore-set* name)
                (and (not *forest-show-hidden*) (forest-dotfile? name))
                (and (not *forest-show-git-ignored*) (forest-git-ignored? path)))
      (define indent (forest-repeat-str "  " depth))
      (define marker (if (is-dir? path) (forest-dir-marker path) "  "))
      (set! result (cons (list path indent marker name) result))
      (when (is-dir? path)
        (unless (hash-contains? *forest-directories* path)
          (set! *forest-directories* (hash-insert *forest-directories* path (> depth 0))))
        (unless (hash-try-get *forest-directories* path)
          (for-each (lambda (child) (walk child (+ depth 1)))
                    (forest-sort-entries (read-dir path)))))))
  (walk (helix-find-workspace) 0)
  (set! *forest-tree* (reverse result)))

(define (forest-parent-path path)
  (trim-end-matches path (string-append (path-separator) (file-name path))))

;; checks for ctrl+ch, since key-event-char reports the plain letter with
;; the ctrl bit set separately in the modifier mask
(define (forest-ctrl-key? event ch)
  (define m (key-event-modifier event))
  (and m
       (not (zero? (bitwise-and m key-modifier-ctrl)))
       (char? (key-event-char event))
       (equal? (key-event-char event) ch)))

(define (forest-half-floor n)
  (let loop ([n n] [h 0])
    (if (< n 2) h (loop (- n 2) (+ h 1)))))

;; marks every old dir between the workspace root and path as open
(define (forest-open-ancestors-for-file! path)
  (define ws (helix-find-workspace))
  (define ws-prefix (string-append ws (path-separator)))
  (when (and (string? path)
             (>= (string-length path) (string-length ws-prefix))
             (equal? (substring path 0 (string-length ws-prefix)) ws-prefix))
    (define (open-up! p)
      (define parent (forest-parent-path p))
      (set! *forest-directories* (hash-insert *forest-directories* parent #f))
      (unless (equal? parent ws)
        (open-up! parent)))
    (open-up! path)))

;; moves the cursor to the file path
(define (forest-seek-file! path)
  (when (string? path)
    (define idx
      (let loop ([items *forest-tree*] [i 0])
        (cond [(null? items) #f]
              [(equal? (car (car items)) path) i]
              [else (loop (cdr items) (+ i 1))])))
    (when idx
      (set! *forest-cursor* idx)
      (set! *forest-window-start*
            (max 0 (- idx (forest-half-floor *forest-visible-height*)))))))

(define (forest-reveal-current-file!)
  (define path (editor-document->path (editor->doc-id (editor-focus))))
  (forest-open-ancestors-for-file! path)
  (forest-build-tree!)
  (forest-seek-file! path))

;; concatenates a list of (typically small) lists using only `cons` - both
;; `append` and `apply append` turned out to cost real, non-trivial time per
;; call in this Steel build, so joining tens of thousands of them one at a
;; time (e.g. one per file/basename) - even though each individual join is
;; tiny - added up to multiple seconds. this walks every list exactly once
;; and never calls `append` at all
(define (forest-prepend-list xs rest)
  (if (null? xs)
      rest
      (cons (car xs) (forest-prepend-list (cdr xs) rest))))

(define (forest-flatten-groups groups-of-lists)
  (if (null? groups-of-lists)
      '()
      (forest-prepend-list (car groups-of-lists) (forest-flatten-groups (cdr groups-of-lists)))))

;; runs a already-spawned reader process and returns its stdout split into
;; non-empty lines, or #f if it errored/wrote to stderr/wasn't spawnable -
;; shared by the fd and rg fast paths below
(define (forest-run-lines proc)
  (with-handler
    (lambda (_) #f)
    (if (not (Ok? proc))
        #f
        (let* ([child (Ok->value proc)]
               [out (read-port-to-string (child-stdout child))]
               [err (trim (read-port-to-string (child-stderr child)))])
          (if (not (string=? err ""))
              #f
              (filter (lambda (l) (> (string-length l) 0)) (split-many out "\n")))))))

;; every ancestor directory implied by a list of relative file paths (not
;; including the files themselves) - rg --files only ever lists files, so
;; this is how directories still end up searchable/shown through that
;; path. doesn't invent directories that contain no files at all (a
;; genuinely empty folder), which a real recursive walk would still find;
;; that's an accepted gap for this fallback, not the fd path
(define (forest-derive-ancestor-dirs rel-paths)
  (define seen (hashset))
  (define acc '())
  (define (add-ancestors! rel)
    (when (string-contains? rel (path-separator))
      (define parent (forest-parent-path rel))
      (unless (hashset-contains? seen parent)
        (set! seen (hashset-insert seen parent))
        (set! acc (cons parent acc))
        (add-ancestors! parent))))
  (for-each add-ancestors! rel-paths)
  acc)

;; fd already knows how to skip .gitignore'd and hidden entries itself
;; (the same `ignore` crate ripgrep uses), natively, during a
;; multi-threaded walk - so this both replaces our own recursive
;; interpreted read-dir walk AND makes the separate `git status
;; --ignored=matching` scan unnecessary for this list. --base-directory
;; means fd already emits workspace-relative paths, no prefix to strip -
;; but it does emit a trailing separator on directory entries ("src/"),
;; which needs trimming so it round-trips through file-name/exact-match
;; checks the same way every other path in this file does
(define (forest-scan-with-fd-bin bin root)
  (define args
    (append (list "--base-directory" root)
            (if *forest-show-hidden* (list "--hidden") '())
            (if *forest-show-git-ignored* (list "--no-ignore-vcs") '())
            (apply append (map (lambda (name) (list "--exclude" name)) (hashset->list *forest-ignore-set*)))
            (list ".")))
  (define lines (forest-run-lines (~> (command bin args) with-stdout-piped with-stderr-piped spawn-process)))
  (and lines (map (lambda (p) (trim-end-matches p (path-separator))) lines)))

;; on Debian/Ubuntu the fd package installs its binary as `fdfind` (`fd`
;; already names an unrelated package there) - try both, same as
;; snacks.nvim's own { "fd", "fdfind" } command list
(define (forest-scan-with-fd root)
  (or (forest-scan-with-fd-bin "fd" root) (forest-scan-with-fd-bin "fdfind" root)))

;; fallback if fd isn't installed but ripgrep is; --files has no
;; --base-directory equivalent, so paths come back prefixed with `root`
;; and need the same manual stripping the slow path already does. and
;; unlike fd, --files never lists directories at all, so those are
;; reconstructed from the file paths afterward
(define (forest-scan-with-rg root)
  (define args
    (append (list "--files" "--no-messages")
            (if *forest-show-hidden* (list "--hidden") '())
            (if *forest-show-git-ignored* (list "--no-ignore-vcs") '())
            (apply append (map (lambda (name) (list "--glob" (string-append "!" name))) (hashset->list *forest-ignore-set*)))
            (list root)))
  (define lines (forest-run-lines (~> (command "rg" args) with-stdout-piped with-stderr-piped spawn-process)))
  (define prefix (string-append root (path-separator)))
  (define files
    (and lines
         (map (lambda (p) (if (starts-with? p prefix) (substring p (string-length prefix) (string-length p)) p))
              lines)))
  (and files (append files (forest-derive-ancestor-dirs files))))

;; `-not -path '*/name/*'` only strips the *contents* of a matched
;; directory, never the bare directory entry itself - `-prune` is the
;; construct that actually excludes both, matching fd/rg's --exclude. this
;; builds the "( -name a -o -name b -o ... )" clause list that precedes it
(define (forest-find-name-clauses names)
  (apply append
         (cons (list "-name" (car names)) (map (lambda (name) (list "-o" "-name" name)) (cdr names)))))

(define (forest-find-prune-args names)
  (if (null? names)
      '()
      (append (list "(") (forest-find-name-clauses names) (list ")" "-prune" "-o" "-print"))))

;; last resort if neither fd nor rg is on PATH: plain POSIX find, still a
;; compiled traversal so it beats the interpreted read-dir walk, but with
;; none of fd/rg's built-in gitignore/hidden awareness - every returned
;; entry still needs the same manual hidden/git-ignored post-filter the
;; slow walk applies by hand. unlike rg --files, -print without -type f
;; already includes directories, so no ancestor-derivation step is needed
(define (forest-scan-with-find root)
  (define args (append (list root) (forest-find-prune-args (hashset->list *forest-ignore-set*))))
  (define lines (forest-run-lines (~> (command "find" args) with-stdout-piped with-stderr-piped spawn-process)))
  (define prefix (string-append root (path-separator)))
  (define rels
    (and lines
         (map (lambda (p) (substring p (string-length prefix) (string-length p)))
              (filter (lambda (p) (starts-with? p prefix)) lines))))
  (and rels
       (filter
        (lambda (rel)
          (define name (file-name rel))
          (not (or (and (not *forest-show-hidden*) (forest-dotfile? name))
                    (and (not *forest-show-git-ignored*) (forest-git-ignored? (string-append root (path-separator) rel))))))
        rels)))

;; the recursive-read-dir walk this all used to be unconditionally: still
;; needed as a final fallback since fd/rg/find might all be missing, and
;; still respects the same hidden/git-ignored toggles by hand since a
;; plain read-dir doesn't know about either on its own
(define (forest-scan-entries-slow! root)
  (define root-prefix (string-append root (path-separator)))
  (define acc '())
  (define (walk dir)
    (for-each
     (lambda (p)
       (define name (file-name p))
       (unless (or (hashset-contains? *forest-ignore-set* name)
                   (and (not *forest-show-hidden*) (forest-dotfile? name))
                   (and (not *forest-show-git-ignored*) (forest-git-ignored? p)))
         (set! acc (cons p acc))
         (when (is-dir? p) (walk p))))
     (with-handler (lambda (_) '()) (read-dir dir))))
  (walk root)
  (map (lambda (p) (substring p (string-length root-prefix) (string-length p))) acc))

;; flat recursive list of every file AND directory for search, independent
;; of the fold state, so a directory name itself can be the best match.
;; prefers fd, then ripgrep, then plain find, all of which enumerate a
;; large repo in a fraction of the time a single-threaded interpreted walk
;; takes; only falls back to walking it ourselves if none of the three is
;; on PATH - same cascade snacks.nvim uses for its own file picker
(define (forest-scan-entries!)
  (define root (helix-find-workspace))
  ;; each step only actually runs if every prior one already came back #f,
  ;; same short-circuiting `or` would give - done this way (rather than
  ;; `or` directly) so the branch that produced the result is still known,
  ;; to report which scanner actually ran
  (define fd-rels (forest-scan-with-fd root))
  (define rg-rels (and (not fd-rels) (forest-scan-with-rg root)))
  (define find-rels (and (not fd-rels) (not rg-rels) (forest-scan-with-find root)))
  (define slow-rels (and (not fd-rels) (not rg-rels) (not find-rels) (forest-scan-entries-slow! root)))
  (define rels (or fd-rels rg-rels find-rels slow-rels))
  (define method (cond [fd-rels "fd"] [rg-rels "rg"] [find-rels "find"] [else "read-dir (slow)"]))
  (set! *forest-all-entries* (sort rels string<?))
  ;; basename -> paths, indexed once here rather than re-derived on every
  ;; keystroke in the search box. built via group-then-bulk-construct rather
  ;; than one hash-insert per entry - hash-insert turned out to be a fresh
  ;; O(n) rebuild per call in this Steel build, so inserting tens of
  ;; thousands of entries one at a time (twice, once more to reverse each
  ;; group) was the actual multi-second freeze on pressing `/`, not the
  ;; fd/rg/find scan itself (which finishes in well under a second)
  (define indexed (forest-index-pairs *forest-all-entries*))
  (define groups (forest-group-by-basename (sort indexed forest-indexed-pair<?)))
  (set! *forest-basename-index* (apply hash (forest-flatten-groups (map (lambda (g) (list (car g) (cdr g))) groups))))
  (set! *forest-unique-basenames* (map car groups)))

;; pairs each relative path with its position in *forest-all-entries* (which
;; is already alphabetically sorted), so basenames can be grouped by sorting
;; on basename below without losing that alphabetical order within a group -
;; needed because `sort` here isn't stable on equal keys
(define (forest-index-pairs rels)
  (let loop ([rs rels] [i 0] [acc '()])
    (if (null? rs)
        (reverse acc)
        (loop (cdr rs) (+ i 1) (cons (list (file-name (car rs)) i (car rs)) acc)))))

(define (forest-indexed-pair<? a b)
  (cond
    [(string<? (car a) (car b)) #t]
    [(string<? (car b) (car a)) #f]
    [else (< (cadr a) (cadr b))]))

;; one forward pass over a list of (basename index rel) triples already
;; sorted by basename (then by original index) collapses runs of equal
;; basenames into (basename . rel-list) groups, each rel-list still in
;; ascending alphabetical order - "the first path for this basename" means
;; the same thing here as it does in the tree display
(define (forest-group-by-basename sorted-triples)
  (if (null? sorted-triples)
      '()
      (let loop ([bn (car (car sorted-triples))]
                 [group (list (caddr (car sorted-triples)))]
                 [rest (cdr sorted-triples)]
                 [acc '()])
        (cond
          [(null? rest) (reverse (cons (cons bn (reverse group)) acc))]
          [(equal? (car (car rest)) bn) (loop bn (cons (caddr (car rest)) group) (cdr rest) acc)]
          [else (loop (car (car rest)) (list (caddr (car rest))) (cdr rest) (cons (cons bn (reverse group)) acc))]))))

;; forest-scan-entries! walks the *entire* workspace (every file and
;; directory, not just what's expanded), purely to build the search
;; index - on a large repo that recursive walk (and the hash-insert per
;; entry) is real interpreted work, and paying for it unconditionally on
;; every tree-open is exactly why opening felt slow even when the search
;; box was never touched. defer it until the search box is actually
;; opened for the first time, then cache it for the rest of the session
(define *forest-entries-scanned?* #f)

(define (forest-ensure-entries-scanned!)
  (unless *forest-entries-scanned?*
    (forest-scan-entries!)
    (set! *forest-entries-scanned?* #t)))

;; keeps the search index in sync after create/rename/delete, but only if
;; it was ever built in the first place - a create before the first `/`
;; shouldn't force that same expensive scan to happen prematurely
(define (forest-rescan-entries-if-loaded!)
  (when *forest-entries-scanned?* (forest-scan-entries!)))

;; climbs from path up to (and including) ws, recording every dir in between
(define (forest-search-add-ancestors acc path ws)
  (let loop ([p (forest-parent-path path)] [acc acc])
    (cond
      [(< (string-length p) (string-length ws)) acc]
      [(hashset-contains? acc p) acc]
      [(equal? p ws) (hashset-insert acc p)]
      [else (loop (forest-parent-path p) (hashset-insert acc p))])))

;; builds a tree (same shape as *forest-tree*) containing matched files AND
;; directories, plus whatever ancestor dirs lead to them, all force-expanded;
;; leaves the real fold state in *forest-directories* untouched so clearing
;; the search restores whatever was open/closed before. A matched directory
;; that isn't itself an ancestor of some other match stays collapsed - it's
;; shown because it matched, not dumped open just for matching
;;
;; this used to walk the real filesystem (read-dir) for every ancestor dir,
;; on every keystroke - in a large repo, a common query like "editor"
;; matching dozens of files across dozens of directories meant dozens of
;; directory-listing syscalls per keystroke, which is exactly the kind of
;; thing that made this laggy. lazyvim/fzf-lua/telescope never touch disk
;; on a per-keystroke basis either: they filter one in-memory snapshot,
;; taken once up front. *forest-all-entries* already IS that snapshot
;; (scanned once by forest-scan-entries!), and since it's sorted
;; lexicographically by full relative path, a parent path always sorts
;; immediately before its descendants - so filtering it directly, in
;; place, reproduces a correct pre-order tree with no recursion and no I/O
(define (forest-build-search-tree!)
  (define ws (helix-find-workspace))
  (define sep (path-separator))
  (define matched-abs (map (lambda (rel) (string-append ws sep rel)) *forest-search-results*))
  (define matched-set (apply hashset matched-abs))
  (define ancestor-set
    (let loop ([paths matched-abs] [acc (hashset)])
      (if (null? paths) acc (loop (cdr paths) (forest-search-add-ancestors acc (car paths) ws)))))
  (define result (list (list ws "" "▼ " (file-name ws))))
  (for-each
   (lambda (rel)
     (define abs (string-append ws sep rel))
     (define dir? (is-dir? abs))
     (define ancestor? (and dir? (hashset-contains? ancestor-set abs)))
     (when (or ancestor? (hashset-contains? matched-set abs))
       (define depth (length (split-many rel sep)))
       (define indent (forest-repeat-str "  " depth))
       (define marker (cond [(not dir?) "  "] [ancestor? "▼ "] [else "▶ "]))
       (set! result (cons (list abs indent marker (file-name abs)) result))))
   *forest-all-entries*)
  (set! *forest-search-tree* (reverse result)))

(define (forest-active-count)
  (if (forest-searching?) (length *forest-search-tree*) (length *forest-tree*)))

(define (forest-sync-visible-height!)
  (define n (forest-active-count))
  (define max-start (max 0 (- n *forest-visible-height*)))
  (unless (equal? *forest-last-visible-height* *forest-visible-height*)
    (set! *forest-last-visible-height* *forest-visible-height*)
    (cond
      [(> *forest-window-start* max-start)
       (set! *forest-window-start* max-start)]
      [(< *forest-cursor* *forest-window-start*)
       (set! *forest-window-start* *forest-cursor*)]
      [(>= *forest-cursor* (+ *forest-window-start* *forest-visible-height*))
       (set! *forest-window-start* (max 0 (- *forest-cursor* (- *forest-visible-height* 1))))])))

(define (forest-cursor-top!)
  (set! *forest-cursor* 0)
  (set! *forest-window-start* 0))

(define (forest-cursor-bottom!)
  (define n (forest-active-count))
  (set! *forest-cursor* (max 0 (- n 1)))
  (set! *forest-window-start* (max 0 (- n *forest-visible-height*))))

(define (forest-cursor-half-page-down!)
  (define n (forest-active-count))
  (define h (forest-half-floor *forest-visible-height*))
  (set! *forest-cursor* (min (max 0 (- n 1)) (+ *forest-cursor* h)))
  (set! *forest-window-start* (min (max 0 (- n *forest-visible-height*)) (+ *forest-window-start* h))))

(define (forest-cursor-half-page-up!)
  (define h (forest-half-floor *forest-visible-height*))
  (set! *forest-cursor* (max 0 (- *forest-cursor* h)))
  (set! *forest-window-start* (max 0 (- *forest-window-start* h))))

(define (forest-cursor-down!)
  (define n (forest-active-count))
  (when (< *forest-cursor* (- n 1))
    (set! *forest-cursor* (+ *forest-cursor* 1))
    (when (> *forest-cursor*
             (+ *forest-window-start* (- *forest-visible-height* 1)))
      (set! *forest-window-start* (+ *forest-window-start* 1)))))

(define (forest-cursor-up!)
  (when (> *forest-cursor* 0)
    (set! *forest-cursor* (- *forest-cursor* 1))
    (when (< *forest-cursor* *forest-window-start*)
      (set! *forest-window-start* (- *forest-window-start* 1)))))

(define (forest-current-entry)
  (define lst (if (forest-searching?) *forest-search-tree* *forest-tree*))
  (and (not (null? lst)) (list-ref lst *forest-cursor*)))

;; classic minimum-window-subsequence search: returns (cons start end) for
;; the *tightest* window in candidate containing query as an ordered
;; (case-insensitive) subsequence, or #f if it isn't a subsequence at all.
;;
;; a single forward-then-backward pass only finds ONE valid window (the
;; first the forward scan happens to complete), which isn't necessarily
;; the tightest one - e.g. "ma" against ".../cmd/.../main.go" can lock
;; onto an early, irrelevant "m" (in "cmd") paired with a stray "a" long
;; before ever reaching the tight "ma" right at "main.go". So: repeatedly
;; find a completion (forward), tighten its start (backward), record it if
;; it beats the best seen, then resume searching *past that window's
;; start* for the next completion, instead of stopping at the first one
(define (forest-match-window query candidate)
  (define q (string-downcase query))
  (define c (string-downcase candidate))
  (define qlen (string-length q))
  (define clen (string-length c))
  (define (find-end from)
    (let loop ([i from] [j 0])
      (cond
        [(= j qlen) (- i 1)]
        [(>= i clen) #f]
        [(char=? (string-ref c i) (string-ref q j)) (loop (+ i 1) (+ j 1))]
        [else (loop (+ i 1) j)])))
  (define (find-start end)
    (let loop ([i end] [j (- qlen 1)])
      (cond
        [(< j 0) (+ i 1)]
        [(char=? (string-ref c i) (string-ref q j)) (loop (- i 1) (- j 1))]
        [else (loop (- i 1) j)])))
  (define (win-len w) (+ (- (cdr w) (car w)) 1))
  (let loop ([from 0] [best #f])
    (define end (find-end from))
    (if (not end)
        best
        (let* ([start (find-start end)]
               [w (cons start end)]
               [better (if (or (not best) (< (win-len w) (win-len best))) w best)])
          ;; a window exactly qlen long is the theoretical best possible -
          ;; can't ever improve on it, so stop instead of scanning the rest
          ;; of the candidate for nothing. without this, a short/common
          ;; token like a single "b" hits its optimum on the very first
          ;; occurrence but keeps scanning to the end of every candidate
          ;; anyway - across thousands of entries, that's the difference
          ;; between instant and a very noticeable stall
          (if (= (win-len better) qlen) better (loop (+ start 1) better))))))

;; a literal contiguous occurrence IS the tightest possible window (length
;; = query length, nothing can beat that), so check for one first via the
;; native string-contains? before ever falling into our own interpreted
;; char-by-char scan - across thousands of entries this fast path (true
;; for the common case: most real matches genuinely are contiguous, e.g.
;; "owner" inside "client-owner-bff") is what actually keeps this usable,
;; since forest-match-window's own loop, however tight algorithmically,
;; still costs real interpreter time per call. Only candidates where the
;; query ISN'T a plain substring - the minority - pay for the full scan
(define (forest-match-span query candidate)
  (define q (string-downcase query))
  (define c (string-downcase candidate))
  (if (string-contains? c q)
      (string-length q)
      (forest-match-span-slow q c)))

(define (forest-match-span-slow q c)
  (define w (forest-match-window q c))
  (and w (+ (- (cdr w) (car w)) 1)))

;; how much slack a token's match span gets before it counts as
;; "scattered" rather than a real, tight hit
(define (forest-span-threshold token) (+ (* 2 (string-length token)) 2))

;; drops candidates that aren't even a real subsequence match at all (see
;; forest-match-span), then among the real matches prefers a tight span
;; (fzf-style gap penalty) over one scattered across the whole string,
;; falling back to every real match if none are tight enough
(define (forest-filter-scattered query candidates)
  (define scored (map (lambda (c) (cons c (forest-match-span query c))) candidates))
  (define real (filter cdr scored))
  (define threshold (forest-span-threshold query))
  (define tight (filter (lambda (p) (<= (cdr p) threshold)) real))
  (map car (if (null? tight) real tight)))

;; a literal/near-literal name match should always outrank a merely
;; fuzzy-subsequence one (e.g. exact "main.go" over "domain.go"). filter is
;; stable, so relative ordering survives within each tier
(define (forest-rank-exact-first query candidates key-fn)
  (define exact (filter (lambda (c) (equal? (key-fn c) query)) candidates))
  (define substr
    (filter (lambda (c) (and (not (equal? (key-fn c) query)) (string-contains? (key-fn c) query)))
            candidates))
  (define rest (filter (lambda (c) (not (string-contains? (key-fn c) query))) candidates))
  (append exact substr rest))

;; matching full relative paths lets a query subsequence-match across
;; directory boundaries into something unrelated (e.g. "editor" spanning
;; commands/engine/steel/mod.rs purely because those letters happen to
;; show up in that order somewhere in the path) - lazyvim's pickers
;; default to matching filenames only, falling back to full-path matching
;; when the query itself looks path-like (contains a separator); a query
;; with more than one word is treated as independent AND-ed terms against
;; the full path, same as fzf/telescope's space-separated search.
;;
;; use the trimmed token, not the raw query - "bff " (trailing space,
;; still a single token once split/filtered) would otherwise ask
;; fuzzy-match to find a literal space inside a filename, which basenames
;; essentially never have, producing "no matches" until a second word
;; makes it fall into the multi-token path instead
(define (forest-single-token-match token)
  (define hits (forest-filter-scattered token (fuzzy-match token *forest-unique-basenames*)))
  (define ranked (forest-rank-exact-first token hits (lambda (bn) bn)))
  (forest-flatten-groups (map (lambda (bn) (or (hash-try-get *forest-basename-index* bn) '())) ranked)))

;; each token independently needs a real AND reasonably tight match, not
;; merely "technically present somewhere" - e.g. "main.go" sneaking in via
;; "workMan/Authorizatio-N.go" is real but scattered
(define (forest-all-present? ss) (or (null? ss) (and (car ss) (forest-all-present? (cdr ss)))))
(define (forest-all-tight? ss ts)
  (or (null? ss) (and (<= (car ss) (forest-span-threshold (car ts))) (forest-all-tight? (cdr ss) (cdr ts)))))

;; nothing ranks the survivors of real/tight filtering by itself, and
;; summing each token's OWN span independently isn't enough: "bff ma"
;; against ".../owner-bff/.../domain/..." can score exactly the same total
;; as ".../some-bff/main.go", because each word is individually just as
;; tight even though they're nowhere near each other in the first path.
;; what actually distinguishes "the words belong together" from "each word
;; coincidentally matched somewhere" is whether their matches sit *close
;; to each other* - so rank by the combined window spanning every token's
;; match, earliest start to latest end, tightest overall first. a query
;; like "owner b" is satisfied identically by a directory and by every
;; file nested inside it (and sometimes by two genuinely distinct
;; directories too), so ties break alphabetically: arbitrary, but
;; consistent and predictable. this positional computation only runs on
;; the (small, already-filtered) survivor list, so paying
;; forest-match-window's full cost here, unlike during filtering, is fine -
;; each candidate's span is computed exactly once, up front, rather than
;; inside the comparator: `sort`'s comparator here can get called far more
;; than n*log(n) times depending on the input's existing order (observed
;; ~n^2/2 times for a few thousand elements), and forest-match-window is
;; expensive enough that recomputing it per-comparison rather than once per
;; candidate was the actual multi-second cost of ranking a mere few hundred
;; survivors
(define (forest-combined-span tokens c)
  (define windows (map (lambda (t) (forest-match-window t c)) tokens))
  (+ (- (apply max (map cdr windows)) (apply min (map car windows))) 1))

(define (forest-rank-multi-token tokens chosen)
  (define scored (map (lambda (c) (cons c (forest-combined-span tokens c))) chosen))
  (define (rank-less? a b)
    (or (< (cdr a) (cdr b)) (and (= (cdr a) (cdr b)) (string<? (car a) (car b)))))
  (map car (sort scored rank-less?)))

;; how many entries to score per tick before yielding back to the event
;; loop - snacks.nvim's matcher does the equivalent by yielding every ~1ms
;; instead of running one long blocking scan; enqueue-thread-local-callback
;; doesn't give us a clock to target a time budget directly, so a fixed
;; batch size is the pragmatic equivalent: small enough that one batch
;; can't itself cause a noticeable stall, however large the repo is
(define *forest-search-chunk-size* 1500)

;; scores one batch of entries against every token, then either finishes
;; (ranks + publishes the result) or re-enqueues itself for the rest -
;; checked against *forest-search-generation* at each step so a newer
;; keystroke aborts a chunked search still in flight, the same way the
;; debounce in forest-schedule-search-refresh! aborts a stale timer.
;;
;; re-enqueues with a 1ms delay rather than enqueue-thread-local-callback
;; (no delay): a zero-delay re-enqueue just gets drained back-to-back
;; within the same tick, which is indistinguishable from one long blocking
;; loop from the user's perspective - a delayed callback is what actually
;; hands control back to Helix's input/render loop between batches
(define (forest-chunked-multi-token-step! gen tokens remaining acc)
  (when (= gen *forest-search-generation*)
    (define batch (forest-take remaining *forest-search-chunk-size*))
    (define rest (forest-drop remaining *forest-search-chunk-size*))
    (define scored (map (lambda (c) (cons c (map (lambda (t) (forest-match-span t c)) tokens))) batch))
    (define acc2 (append acc scored))
    (if (null? rest)
        (forest-finish-chunked-search! gen tokens acc2)
        (enqueue-thread-local-callback-with-delay
         1
         (lambda () (forest-chunked-multi-token-step! gen tokens rest acc2))))))

(define (forest-finish-chunked-search! gen tokens scored)
  (when (= gen *forest-search-generation*)
    (define real (filter (lambda (p) (forest-all-present? (cdr p))) scored))
    (define tight (filter (lambda (p) (forest-all-tight? (cdr p) tokens)) real))
    (define chosen (map car (if (null? tight) real tight)))
    (set! *forest-search-results* (forest-rank-multi-token tokens chosen))
    (forest-build-search-tree!)
    (if (forest-searching?) (forest-search-reset-cursor!) (forest-restore-saved-cursor!))
    (helix.redraw)))

;; returns #t if it finished synchronously (the caller should reset the
;; cursor/redraw itself right away), or #f if it handed off to the
;; chunked async path above (which does its own cursor reset/redraw once
;; every batch has actually been scored)
(define (forest-refresh-search!)
  (cond
    [(not (forest-searching?))
     (set! *forest-search-results* '())
     (set! *forest-search-tree* '())
     #t]
    [else
     (define tokens (filter (lambda (s) (> (string-length s) 0)) (split-many *forest-query* " ")))
     (cond
       [(null? tokens)
        (set! *forest-search-results* '())
        (set! *forest-search-tree* '())
        #t]
       [(and (= (length tokens) 1) (not (string-contains? *forest-query* (path-separator))))
        (set! *forest-search-results* (forest-single-token-match (car tokens)))
        (forest-build-search-tree!)
        #t]
       [else
        (forest-chunked-multi-token-step!
         *forest-search-generation*
         tokens
         *forest-all-entries*
         '())
        #f])]))

;; the search tree is laid out in filesystem order (dirs before files,
;; alphabetic), which has nothing to do with match quality; find where
;; fuzzy-match's best hit (its first result) landed in that tree instead of
;; just taking whichever match happens to appear first structurally
(define (forest-search-best-match-index)
  (if (null? *forest-search-results*)
      0
      (let ([best-path (string-append (helix-find-workspace) (path-separator) (car *forest-search-results*))])
        (let loop ([items *forest-search-tree*] [i 0])
          (cond
            [(null? items) 0]
            [(equal? (car (car items)) best-path) i]
            [else (loop (cdr items) (+ i 1))])))))

(define (forest-search-reset-cursor!)
  (define idx (forest-search-best-match-index))
  (set! *forest-cursor* idx)
  (set! *forest-window-start* (max 0 (- idx (forest-half-floor *forest-visible-height*)))))

;; wherever the cursor/scroll sat in the full tree right before a search
;; started, so clearing the search can put them back instead of jumping to
;; the top
(define *forest-saved-cursor* 0)
(define *forest-saved-window-start* 0)

(define (forest-restore-saved-cursor!)
  (define n (length *forest-tree*))
  (set! *forest-cursor* (max 0 (min *forest-saved-cursor* (- n 1))))
  (set! *forest-window-start*
        (max 0 (min *forest-saved-window-start* (max 0 (- n *forest-visible-height*))))))

;; typing quickly shouldn't force a full synchronous rescan on every
;; single keystroke - lazyvim's pickers (fzf-lua/telescope/snacks) never
;; block the UI while you type either. debounce: bump a generation counter
;; on every keystroke and only actually refresh after a short quiet period,
;; bailing out if a newer keystroke has since superseded it. The query
;; *text* itself still updates immediately (so what you see you typed is
;; never laggy) - only the filtered results/cursor lag slightly behind
(define *forest-search-generation* 0)
(define *forest-search-debounce-ms* 60)

(define (forest-schedule-search-refresh!)
  (set! *forest-search-generation* (+ *forest-search-generation* 1))
  (define gen *forest-search-generation*)
  (enqueue-thread-local-callback-with-delay
   *forest-search-debounce-ms*
   (lambda ()
     (when (= gen *forest-search-generation*)
       ;; forest-refresh-search! itself hands the multi-token case off to
       ;; the chunked async path, which does its own cursor reset/redraw
       ;; once every batch is actually scored - only do it here when the
       ;; refresh was synchronous (single-token, or the query is empty)
       (when (forest-refresh-search!)
         (if (forest-searching?) (forest-search-reset-cursor!) (forest-restore-saved-cursor!))
         (helix.redraw))))))

(define (forest-type! ch)
  (set! *forest-query* (string-append *forest-query* (string ch)))
  (forest-schedule-search-refresh!))

(define (forest-backspace!)
  (define len (string-length *forest-query*))
  (when (> len 0)
    (set! *forest-query* (substring *forest-query* 0 (- len 1))))
  (forest-schedule-search-refresh!))

;; / starts a new query  and letters stay free for single-key commands
;; leaves the cursor where it already is: there's no query yet to compute a
;; best match from, so the full tree just keeps showing its current position
(define (forest-enter-search!)
  ;; first time the search box is actually used this session - this is
  ;; where the one-time cost of indexing the whole repo lands, not on
  ;; every tree-open
  (forest-ensure-entries-scanned!)
  (unless (forest-searching?)
    (set! *forest-saved-cursor* *forest-cursor*)
    (set! *forest-saved-window-start* *forest-window-start*))
  (set! *forest-typing?* #t)
  (set! *forest-pending-g?* #f)
  (set! *forest-query* "")
  ;; invalidates any refresh a previous typing session left pending
  (set! *forest-search-generation* (+ *forest-search-generation* 1))
  (forest-refresh-search!))

(define (forest-clear-search!)
  (set! *forest-query* "")
  (set! *forest-search-generation* (+ *forest-search-generation* 1))
  (forest-refresh-search!)
  (forest-restore-saved-cursor!))

;; Enter on a search hit always drops back to the full tree with that
;; entry's real ancestors expanded and the cursor on it, mirroring a
;; "reveal" action. A directory hit is expanded in place and left focused
;; there; a file hit is also opened, handing focus to the editor
(define (forest-search-confirm!)
  (define entry (forest-current-entry))
  (set! *forest-typing?* #f)
  (forest-clear-search!)
  (cond
    [(not entry) event-result/consume]
    [else
     (define path (car entry))
     (forest-open-ancestors-for-file! path)
     (cond
       [(is-dir? path)
        (set! *forest-directories* (hash-insert *forest-directories* path #f))
        (forest-build-tree!)
        (forest-seek-file! path)
        event-result/consume]
       [else
        (forest-build-tree!)
        (forest-seek-file! path)
        (set! *forest-focused* #f)
        (enqueue-thread-local-callback (lambda () (helix.open path)))
        event-result/close])]))

;; refreshes the view after an eaction like deletion
(define (forest-refresh-all!)
  (define old *forest-cursor*)
  (forest-build-tree!)
  (forest-rescan-entries-if-loaded!)
  (forest-refresh-search!)
  (set! *forest-cursor* (min old (max 0 (- (forest-active-count) 1)))))

;; the `R` key: same as forest-refresh-all!, plus re-running the (much
;; pricier) git-ignored scan, since that's the one thing a plain refresh
;; doesn't pick up on its own
(define (forest-refresh-all-and-rescan-git!)
  (forest-scan-git-ignored! (helix-find-workspace))
  (forest-refresh-all!))

(define *forest-refresh-mini-fn* #f)

;; refreshes whichever style is active immediatelly
(define (forest-refresh-current-style!)
  (if (and (equal? *forest-style* 'mini) *forest-refresh-mini-fn*)
      (*forest-refresh-mini-fn*)
      (forest-refresh-all!)))

(define (forest-toggle-hidden!)
  (set! *forest-show-hidden* (not *forest-show-hidden*))
  (forest-info (if *forest-show-hidden* "forest: showing dotfiles" "forest: hiding dotfiles"))
  (forest-refresh-current-style!))

(define (forest-toggle-git-ignored!)
  (set! *forest-show-git-ignored* (not *forest-show-git-ignored*))
  (forest-info (if *forest-show-git-ignored* "forest: showing git-ignored" "forest: hiding git-ignored"))
  (forest-refresh-current-style!))

;; no-op while searching: the search tree force-expands every ancestor dir
;; regardless of fold state, so toggling would only corrupt state invisibly
(define (forest-toggle-dir! path)
  (unless (forest-searching?)
    (set! *forest-directories*
          (hash-insert *forest-directories* path (not (hash-try-get *forest-directories* path))))
    (define old *forest-cursor*)
    (forest-build-tree!)
    (set! *forest-cursor* (min old (max 0 (- (length *forest-tree*) 1))))))

(define (forest-activate!)
  (define entry (forest-current-entry))
  (cond
    [(not entry) event-result/consume]
    [(is-file? (car entry))
     (define path (car entry))
     ;; hand focus to the buffer about to open
     (set! *forest-focused* #f)
     (enqueue-thread-local-callback (lambda () (helix.open path)))
     event-result/close]
    [(is-dir? (car entry))
     (forest-toggle-dir! (car entry))
     event-result/consume]))

(define (forest-dir-open? path)
  (and (hash-contains? *forest-directories* path) (not (hash-try-get *forest-directories* path))))

;; l: expands a closed dir, opens a file, no-op on an already-open dir
(define (forest-expand!)
  (define entry (forest-current-entry))
  (cond
    [(not entry) event-result/consume]
    [(is-dir? (car entry))
     (unless (forest-dir-open? (car entry)) (forest-toggle-dir! (car entry)))
     event-result/consume]
    [(forest-searching?) (forest-search-confirm!)]
    [else (forest-activate!)]))

;; h: collapses an open dir, else jumps up to and collapses the parent dir
(define (forest-collapse!)
  (define entry (forest-current-entry))
  (cond
    [(or (not entry) (forest-searching?)) event-result/consume]
    [(forest-dir-open? (car entry))
     (forest-toggle-dir! (car entry))
     event-result/consume]
    [else
     (define parent (forest-parent-path (car entry)))
     (when (forest-dir-open? parent) (forest-toggle-dir! parent))
     (forest-seek-file! parent)
     event-result/consume]))

(define (forest-unfocus!)
  (set! *forest-focused* #f))

;; leaves the tree focused but pops it off the stack, so the editor gets input again
;; this has to be reachable from inside forest-handle-event-fg directly: while focused,
;; the fg component owns every keypress, so a global leader keymap like space+e never
;; reaches Helix's keymap layer to re-invoke forest-open
;;@doc
;; Give keyboard focus back to the editor, e.g. after another component (a picker) opened
;; a file while the tree was focused and didn't know to hand focus back itself.
(define (forest-switch-to-editor!)
  (pop-last-component-by-name! "forest-fg")
  (forest-unfocus!)
  ;; set! returns the variable's previous value in Steel, so without this
  ;; the #true/#false from forest-unfocus! leaks out as this command's
  ;; result and gets echoed when run as a typable command
  void)

(define (forest-close!)
  (set! *forest-active* #f)
  (set! *forest-focused* #f)
  (pop-last-component-by-name! "forest-fg")
  (pop-last-component-by-name! "forest-bg"))

(define (forest-wider!)
  (set! *forest-width* (min *forest-max-width* (+ *forest-width* 2)))
  (helix.redraw))

(define (forest-narrower!)
  (set! *forest-width* (max *forest-min-width* (- *forest-width* 2)))
  (helix.redraw))

(define *forest-modal-open?* #f)
(define *forest-modal-mode* 'input)
(define *forest-modal-title* "")
(define *forest-modal-label* "")
(define *forest-modal-buffer* "")
(define *forest-modal-callback* #f)
(define *forest-modal-confirm-selected* 'no) ; 'no or 'yes, 'no is the safe default

(struct ForestModalState ())

(define (forest-modal-width rect)
  (define content-len (+ (string-length *forest-modal-label*) (string-length *forest-modal-buffer*)))
  ;; the button row needs room for " No " + gap + " Yes " regardless of
  ;; how short the message is
  (define min-content (if (equal? *forest-modal-mode* 'confirm) (max content-len 20) content-len))
  (min (- (area-width rect) 4) (max 40 (+ min-content 4))))

;; the confirm modal has an extra row for the No/Yes buttons
(define (forest-modal-height)
  (if (equal? *forest-modal-mode* 'confirm) 4 3))

(define (forest-modal-origin rect)
  (define w (forest-modal-width rect))
  (define h (forest-modal-height))
  (define x (quotient (- (area-width rect) w) 2))
  (define y (quotient (- (area-height rect) h) 2))
  (list x y w h))

(define (forest-modal-render state rect frame)
  (define origin (forest-modal-origin rect))
  (define x (list-ref origin 0))
  (define y (list-ref origin 1))
  (define w (list-ref origin 2))
  (define h (list-ref origin 3))
  (define bg-style (theme-scope-ref "ui.background"))
  (define text-style (theme-scope-ref "ui.text"))
  (define hl-style (theme-scope-ref "ui.menu.selected"))
  (buffer/clear-with frame (area x y w h) bg-style)
  (forest-render-titled-box! frame x y w h bg-style bg-style *forest-modal-title* (style-with-bold text-style))
  (if (equal? *forest-modal-mode* 'confirm)
      (let* ([no-label " No "]
             [yes-label " Yes "]
             [gap "   "]
             [total-w (+ (string-length no-label) (string-length gap) (string-length yes-label))]
             [start-x (+ x (quotient (max 0 (- w total-w)) 2))]
             [no-style (if (equal? *forest-modal-confirm-selected* 'no) hl-style text-style)]
             [yes-style (if (equal? *forest-modal-confirm-selected* 'yes) hl-style text-style)])
        (frame-set-string! frame (+ x 1) (+ y 1) (forest-truncate *forest-modal-label* (- w 2)) text-style)
        (frame-set-string! frame start-x (+ y 2) no-label no-style)
        (frame-set-string! frame (+ start-x (string-length no-label) (string-length gap)) (+ y 2) yes-label yes-style))
      (let ([text (string-append *forest-modal-label* *forest-modal-buffer*)])
        (frame-set-string! frame (+ x 1) (+ y 1) (forest-truncate text (- w 2)) text-style))))

(define (forest-modal-cursor-fn state rect)
  (if (equal? *forest-modal-mode* 'confirm)
      #f ; buttons, not text entry: no caret needed
      (let* ([origin (forest-modal-origin rect)]
             [x (list-ref origin 0)]
             [y (list-ref origin 1)])
        (position (+ y 1) (+ x 1 (string-length *forest-modal-label*) (string-length *forest-modal-buffer*))))))

(define (forest-modal-confirm-finish! confirmed?)
  (define cb *forest-modal-callback*)
  (set! *forest-modal-callback* #f)
  (set! *forest-modal-open?* #f)
  (when cb (enqueue-thread-local-callback (lambda () (cb confirmed?))))
  event-result/close)

(define (forest-modal-handle-event-confirm state event)
  (define ch (key-event-char event))
  (cond
    [(key-event-enter? event)
     (forest-modal-confirm-finish! (equal? *forest-modal-confirm-selected* 'yes))]
    [(key-event-escape? event) (forest-modal-confirm-finish! #f)]
    [(or (key-event-left? event) (key-event-right? event) (key-event-tab? event)
         (and (char? ch) (or (equal? ch #\h) (equal? ch #\l))))
     (set! *forest-modal-confirm-selected*
           (if (equal? *forest-modal-confirm-selected* 'no) 'yes 'no))
     event-result/consume]
    [(and (char? ch) (equal? ch #\y)) (forest-modal-confirm-finish! #t)]
    [(and (char? ch) (equal? ch #\n)) (forest-modal-confirm-finish! #f)]
    [else event-result/consume]))

(define (forest-modal-handle-event state event)
  (define ch (key-event-char event))
  (cond
    [(equal? *forest-modal-mode* 'confirm) (forest-modal-handle-event-confirm state event)]
    [(key-event-enter? event)
     (define result *forest-modal-buffer*)
     (define cb *forest-modal-callback*)
     (set! *forest-modal-callback* #f)
     (set! *forest-modal-open?* #f)
     (when cb (enqueue-thread-local-callback (lambda () (cb result))))
     event-result/close]
    [(key-event-escape? event)
     (set! *forest-modal-callback* #f)
     (set! *forest-modal-open?* #f)
     event-result/close]
    [(key-event-backspace? event)
     (define len (string-length *forest-modal-buffer*))
     (when (> len 0)
       (set! *forest-modal-buffer* (substring *forest-modal-buffer* 0 (- len 1))))
     event-result/consume]
    [(char? ch)
     (set! *forest-modal-buffer* (string-append *forest-modal-buffer* (string ch)))
     event-result/consume]
    [else event-result/consume]))

(define (forest-show-modal! mode title label initial-value callback)
  (set! *forest-modal-open?* #t)
  (set! *forest-modal-mode* mode)
  (set! *forest-modal-title* title)
  (set! *forest-modal-label* label)
  (set! *forest-modal-buffer* initial-value)
  (set! *forest-modal-callback* callback)
  (when (equal? mode 'confirm) (set! *forest-modal-confirm-selected* 'no))
  (push-component!
   (new-component! "forest-modal"
                   (ForestModalState)
                   forest-modal-render
                   (hash "handle_event" forest-modal-handle-event
                         "cursor" forest-modal-cursor-fn))))

;; shells out to cp -R since steel has no recursive-copy builtin
(define (forest-run-cp-r! from-path to-path)
  (let ([proc (~> (command "cp" (list "-R" from-path to-path))
                  with-stdout-piped
                  with-stderr-piped
                  spawn-process)])
    (if (Ok? proc)
        (let ([stderr (read-port-to-string (child-stderr (Ok->value proc)))])
          (when (not (string=? (trim stderr) ""))
            (error (trim stderr))))
        (error "cp: could not spawn process"))))

;; shells out to mv mkdir since steel has no rename builtin
(define (forest-run-mv! from-path to-path)
  (let ([proc (~> (command "mv" (list from-path to-path))
                  with-stdout-piped
                  with-stderr-piped
                  spawn-process)])
    (if (Ok? proc)
        (let ([stderr (read-port-to-string (child-stderr (Ok->value proc)))])
          (when (not (string=? (trim stderr) ""))
            (error (trim stderr))))
        (error "mv: could not spawn process"))))

(define (forest-run-mkdir-p! path)
  (let ([proc (~> (command "mkdir" (list "-p" path))
                  with-stdout-piped
                  with-stderr-piped
                  spawn-process)])
    (if (Ok? proc)
        (let ([stderr (read-port-to-string (child-stderr (Ok->value proc)))])
          (when (not (string=? (trim stderr) ""))
            (error (trim stderr))))
        (error "mkdir: could not spawn process"))))

(define (forest-prompt-create!)
  (define entry (forest-current-entry))
  (when entry
    (define path (car entry))
    (define base (if (is-dir? path)
                      (string-append path (path-separator))
                      (trim-end-matches path (file-name path))))
    (enqueue-thread-local-callback
     (lambda ()
       (forest-show-modal!
        'input
        (string-append "New (end with " (path-separator) " for dir): ")
        ""
        (forest-relpath base)
        (lambda (name)
          (define full (string-append (helix-find-workspace) (path-separator) name))
          (with-handler
            (lambda (err) (forest-error (string-append "create failed: " (error-object-message err))))
            (begin
              (if (ends-with? name (path-separator))
                  (forest-run-mkdir-p! full)
                  (begin
                    (helix.vsplit-new)
                    (helix.open full)
                    (helix.write full)
                    (helix.quit)))
              (forest-info (string-append "created " name))))
          (enqueue-thread-local-callback forest-refresh-all!)))))))

(define (forest-prompt-rename!)
  (define entry (forest-current-entry))
  (when entry
    (define path (car entry))
    (define name (file-name path))
    (define dir (trim-end-matches path (string-append (path-separator) name)))
    (enqueue-thread-local-callback
     (lambda ()
       (forest-show-modal!
        'input
        "Rename:"
        ""
        name
        (lambda (new-name)
          (when (and (not (equal? new-name "")) (not (equal? new-name name)))
            (with-handler
              (lambda (err) (forest-error (string-append "rename failed: " (error-object-message err))))
              (begin
                (forest-run-mv! path (string-append dir (path-separator) new-name))
                (forest-info (string-append "renamed " name " -> " new-name))))
            (enqueue-thread-local-callback forest-refresh-all!))))))))

(define (forest-prompt-delete!)
  (define entry (forest-current-entry))
  (when entry
    (define path (car entry))
    (define name (file-name path))
    (define kind (if (is-dir? path) "directory" "file"))
    (enqueue-thread-local-callback
     (lambda ()
       (forest-show-modal!
        'confirm
        (string-append "Delete " kind " '" name "'?")
        ""
        ""
        (lambda (confirmed?)
          (when confirmed?
            (with-handler
              (lambda (err) (forest-error (string-append "delete failed: " (error-object-message err))))
              (begin
                (if (is-dir? path)
                    (delete-directory! path) ; only works if empty
                    (delete-file! path))
                (forest-info (string-append "deleted " name))))
            (enqueue-thread-local-callback forest-refresh-all!))))))))

(define (forest-yank!)
  (define entry (forest-current-entry))
  (when entry
    (set! *forest-clipboard-path* (car entry))
    (set! *forest-clipboard-mode* 'copy)
    (forest-info (string-append "copied " (file-name (car entry))))))

(define (forest-cut!)
  (define entry (forest-current-entry))
  (when entry
    (set! *forest-clipboard-path* (car entry))
    (set! *forest-clipboard-mode* 'cut)
    (forest-info (string-append "cut " (file-name (car entry))))))

;; pastes into the selected directory, or alongside the selected file (in
;; its parent directory) - same target-directory convention forest-prompt-
;; create! already uses. Refuses to overwrite an existing entry rather
;; than silently clobbering it or auto-renaming
;; splits a name into (base . ext), ext including the leading "."; a dot
;; at position 0 (a hidden file like ".gitignore") doesn't count as an
;; extension separator, so the whole name is treated as the base instead
;; of producing an odd "_1.gitignore"-style result
(define (forest-name-parts name)
  (define len (string-length name))
  (let loop ([i (- len 1)])
    (cond
      [(<= i 0) (cons name "")]
      [(char=? (string-ref name i) #\.) (cons (substring name 0 i) (substring name i len))]
      [else (loop (- i 1))])))

;; the plain name if it's free, else base_1.ext, base_2.ext, ... until one
;; isn't taken - only used for copy, so pasting a copy alongside (or into)
;; the same folder its original already lives in just makes another one,
;; instead of erroring
(define (forest-unique-dest target-dir name)
  (define first-try (string-append target-dir (path-separator) name))
  (if (not (or (is-dir? first-try) (is-file? first-try)))
      first-try
      (let* ([parts (forest-name-parts name)]
             [base (car parts)]
             [ext (cdr parts)])
        (let loop ([n 1])
          (define candidate (string-append target-dir (path-separator) base "_" (number->string n) ext))
          (if (or (is-dir? candidate) (is-file? candidate)) (loop (+ n 1)) candidate)))))

(define (forest-paste!)
  (define entry (forest-current-entry))
  (cond
    [(not *forest-clipboard-path*) (forest-error "clipboard is empty")]
    [(not entry) (forest-error "nothing selected to paste into")]
    [else
     (define path (car entry))
     (define target-dir
       (if (is-dir? path) path (trim-end-matches path (string-append (path-separator) (file-name path)))))
     (define src *forest-clipboard-path*)
     (define name (file-name src))
     (define mode *forest-clipboard-mode*)
     (define dest
       (if (equal? mode 'copy)
           (forest-unique-dest target-dir name)
           (string-append target-dir (path-separator) name)))
     (cond
       [(equal? src dest) (forest-error "can't paste into the same location")]
       ;; copy never collides (forest-unique-dest already numbered around
       ;; it); cut still refuses to clobber an existing entry
       [(and (equal? mode 'cut) (or (is-dir? dest) (is-file? dest)))
        (forest-error (string-append name " already exists here"))]
       [else
        (with-handler
          (lambda (err) (forest-error (string-append "paste failed: " (error-object-message err))))
          (begin
            (if (equal? mode 'cut) (forest-run-mv! src dest) (forest-run-cp-r! src dest))
            (forest-info
             (string-append (if (equal? mode 'cut) "moved " "copied ") name " to " (forest-relpath dest)))
            ;; cut is a one-time move: clear the clipboard so a stray
            ;; second paste doesn't try to move an already-moved path.
            ;; copy stays in the clipboard so it can be pasted repeatedly
            (when (equal? mode 'cut)
              (set! *forest-clipboard-path* #f)
              (set! *forest-clipboard-mode* #f))))
        (enqueue-thread-local-callback forest-refresh-all!)])]))

(struct ForestBgState ())

;; panel's left edge is 0 when left else put against the right edge
(define (forest-panel-x0 rect w)
  (if (equal? *forest-side* 'right) (- (area-width rect) w) 0))

;; Dock rects span the full height, but the bottom terminal overlays the
;; bottom of the screen. Keep the tree the same height as the editor area
;; so it never renders underneath the terminal.
(define (forest-visible-rect rect)
  (area (area-x rect)
        (area-y rect)
        (area-width rect)
        (max 1 (- (area-height rect) (ghosterm.terminal-bottom-dock-size)))))

(define (forest-render-bg state rect frame)
  (define visible (forest-visible-rect rect))
  (define w (min *forest-width* (area-width visible)))
  (define h (area-height visible))
  (define x0 (+ (area-x visible) (forest-panel-x0 visible w)))
  (define y0 (area-y visible))
  (set! *forest-visible-height* (max 1 (- h *forest-search-height*)))
  (forest-sync-visible-height!)

  ;; theme components
  (define bg-style (forest-panel-bg-style))
  (define base-bg-color (style->bg bg-style))
  (define text-style (theme-scope-ref "ui.text"))
  (define raw-hl-style (theme-scope-ref "ui.menu.selected"))
  (define dir-color (forest-dir-color))
  (define dir-style (style-fg text-style dir-color))
  (define dim-style (style-with-dim (theme-scope-ref "ui.text")))
  ;; only the highlight bar dims once focus has moved to the editor; the
  ;; text/dir colors stay at full strength either way
  (define hl-bar-style (if *forest-focused* raw-hl-style (forest-dim-bg raw-hl-style base-bg-color 55)))
  ;; a highlighted directory gets a blue bar instead of the generic
  ;; selection color, so it still reads as "a directory" while selected
  (define dir-hl-bar-style
    (if *forest-focused*
        (style-bg raw-hl-style dir-color)
        (forest-dim-bg (style-bg raw-hl-style dir-color) base-bg-color 55)))

  ;; no border for cleaner look
  (define panel-area (area x0 y0 w h))
  (buffer/clear-with frame panel-area bg-style)

  (forest-render-titled-box! frame x0 y0 w *forest-search-height*
                             bg-style bg-style "Explorer" (style-with-bold text-style))
  (frame-set-string! frame (+ x0 1) (+ y0 1)
                     (forest-truncate (string-append *forest-search-prompt* *forest-query*) (- w 2))
                     text-style)

  (define list-y0 (+ y0 *forest-search-height*))
  ;; 1-column left padding so the cursor (parked at x0) doesn't sit right
  ;; on top of the root dir's ▶/▼ marker
  (define content-x0 (+ x0 1))
  (define max-text-w (- w 2))

  (define active-tree (if (forest-searching?) *forest-search-tree* *forest-tree*))

  (if (and (forest-searching?) (null? *forest-search-results*))
      (frame-set-string! frame content-x0 list-y0 "(no matches)" dim-style)
      (let ([visible (forest-take (forest-drop active-tree *forest-window-start*)
                                   *forest-visible-height*)])
        (let loop ([items visible] [row 0])
          (unless (or (null? items) (>= row *forest-visible-height*))
            (define entry (car items))
            (define abs-idx (+ *forest-window-start* row))
            (define path (list-ref entry 0))
            (define indent (list-ref entry 1))
            (define marker (list-ref entry 2))
            (define name (list-ref entry 3))
            (define prefix (string-append indent marker))
            (define dir? (is-dir? path))
            (define icon (if dir? (glyph-dir-icon name) (glyph-icon name)))
            (define icon-color (if dir? (glyph-dir-color name) (glyph-color name)))
            (define y (+ list-y0 row))
            (define hl? (= abs-idx *forest-cursor*))
            (define row-hl-style (if dir? dir-hl-bar-style hl-bar-style))
            (define row-style (cond [hl? row-hl-style] [dir? dir-style] [else text-style]))
            (define prefix-w (string-length prefix))
            (define icon-w (string-length icon))
            (define name-x (+ content-x0 prefix-w icon-w 1))
            (define avail (max 0 (- max-text-w prefix-w icon-w 1)))
            (when hl?
              (frame-set-string! frame x0 y (make-string w #\space) row-hl-style))
            (frame-set-string! frame content-x0 y prefix row-style)
            (frame-set-string! frame (+ content-x0 prefix-w) y icon (glyph-style icon-color #:base row-style))
            (frame-set-string! frame name-x y (forest-truncate name avail) row-style)
            (loop (cdr items) (+ row 1)))))))

(define (forest-handle-event-bg state event)
  ;; makes the editor receive events while the panel is unfocused
  event-result/ignore)

(struct ForestFgState ())

(define (forest-render-fg state rect frame) void) ; bg handles all drawing

;; always claims the terminal cursor while the tree is focused (even when
;; just browsing, not typing) so the editor's cursor doesn't stay visible
;; and blinking behind the panel
(define (forest-cursor-fn-fg state area)
  (define visible (forest-visible-rect area))
  (define w (min *forest-width* (area-width visible)))
  (define x0 (+ (area-x visible) (forest-panel-x0 visible w)))
  (define y0 (area-y visible))
  (if *forest-typing?*
      (position (+ y0 1) (+ x0 1 (string-length *forest-search-prompt*) (string-length *forest-query*)))
      (position (+ y0 *forest-search-height* (- *forest-cursor* *forest-window-start*)) x0)))

(define (forest-handle-event-typing state event)
  (define ch (key-event-char event))
  (cond
    [(key-event-enter? event) (forest-search-confirm!)]
    [(key-event-escape? event)
     ;; leaves the filtered results in place
     ;; stops updating the query
     (set! *forest-typing?* #f)
     event-result/consume]
    [(key-event-backspace? event)
     (forest-backspace!)
     event-result/consume]
    [(or (key-event-down? event) (forest-ctrl-key? event #\n))
     (forest-cursor-down!)
     event-result/consume]
    [(or (key-event-up? event) (forest-ctrl-key? event #\p))
     (forest-cursor-up!)
     event-result/consume]
    [(char? ch)
     (forest-type! ch)
     event-result/consume]
    [else event-result/consume]))

(define (forest-handle-event-command state event)
  (define ch (key-event-char event))
  ;; any key other than g cancels a pending gg chord
  (define was-pending-g? *forest-pending-g?*)
  (unless (and (char? ch) (equal? ch #\g))
    (set! *forest-pending-g?* #f))
  (cond
    [(or (key-event-down? event) (forest-ctrl-key? event #\n)) (forest-cursor-down!) event-result/consume]
    [(or (key-event-up? event) (forest-ctrl-key? event #\p)) (forest-cursor-up!) event-result/consume]
    [(key-event-enter? event) (if (forest-searching?) (forest-search-confirm!) (forest-activate!))]

    [(forest-ctrl-key? event #\u) (forest-cursor-half-page-up!) event-result/consume]
    [(forest-ctrl-key? event #\d) (forest-cursor-half-page-down!) event-result/consume]

    [(and (char? ch) (equal? ch #\g))
     (if was-pending-g?
         (forest-cursor-top!)
         (set! *forest-pending-g?* #t))
     event-result/consume]
    [(and (char? ch) (equal? ch #\G)) (forest-cursor-bottom!) event-result/consume]
    [(key-event-tab? event)
     (define entry (forest-current-entry))
     (when (and entry (is-dir? (car entry))) (forest-toggle-dir! (car entry)))
     event-result/consume]

    ;; escalating escape: 1st (while typing) stops typing but keeps the
    ;; filtered tree, 2nd clears the filter back to the full tree, 3rd
    ;; finally leaves focus to the editor (keeps explorer open/hidden state)
    [(and (key-event-escape? event) (forest-searching?))
     (forest-clear-search!)
     event-result/consume]
    [(key-event-escape? event)
     (forest-switch-to-editor!)
     event-result/consume]

    [(and (char? ch) (equal? ch #\/))
     (forest-enter-search!)
     event-result/consume]

    [(key-event-backspace? event)
     (forest-clear-search!)
     event-result/consume]

    [(and (char? ch) (equal? ch #\j)) (forest-cursor-down!) event-result/consume]
    [(and (char? ch) (equal? ch #\k)) (forest-cursor-up!) event-result/consume]
    [(and (char? ch) (equal? ch #\l)) (forest-expand!)]
    [(and (char? ch) (equal? ch #\h)) (forest-collapse!)]

    [(and (char? ch) (equal? ch #\q))
     (forest-close!)
     event-result/close] ; pops fg; forest-close! already popped bg

    [(and (char? ch) (equal? ch #\a)) (forest-prompt-create!) event-result/consume]
    [(and (char? ch) (equal? ch #\r)) (forest-prompt-rename!) event-result/consume]
    [(and (char? ch) (equal? ch #\d)) (forest-prompt-delete!) event-result/consume]
    [(and (char? ch) (equal? ch #\R)) (forest-refresh-all-and-rescan-git!) event-result/consume]

    [(and (char? ch) (equal? ch #\y)) (forest-yank!) event-result/consume]
    [(and (char? ch) (equal? ch #\x)) (forest-cut!) event-result/consume]
    [(and (char? ch) (equal? ch #\p)) (forest-paste!) event-result/consume]

    [(and (char? ch) (equal? ch #\.)) (forest-toggle-hidden!) event-result/consume]
    [(and (char? ch) (equal? ch #\i)) (forest-toggle-git-ignored!) event-result/consume]

    [(and (char? ch) (or (equal? ch #\+) (equal? ch #\=))) (forest-wider!) event-result/consume]
    [(and (char? ch) (equal? ch #\-)) (forest-narrower!) event-result/consume]

    [else event-result/consume])) ; block unknown keys from editor while focused

(define (forest-handle-event-fg state event)
  (cond
    [*forest-modal-open?* event-result/ignore]
    [*forest-typing?* (forest-handle-event-typing state event)]
    [else (forest-handle-event-command state event)]))

(define (forest-focused? _) *forest-focused*)

(define (forest-placement _state)
  (dock *forest-side* *forest-width* #:order 2))

(define (forest-make-bg-component)
  (new-component! "forest-bg"
                  (ForestBgState)
                  forest-render-bg
                  (hash "handle_event" forest-handle-event-bg
                        "placement" forest-placement
                        "restore" 'forest-restore!)))

(define (forest-make-fg-component)
  (new-component! "forest-fg"
                  (ForestFgState)
                  forest-render-fg
                  (hash "handle_event" forest-handle-event-fg
                        "cursor" forest-cursor-fn-fg
                        "focused" forest-focused?
                        "placement" forest-placement
                        "restore" 'forest-restore!)))

;; Restore entrypoint for Helix config reloads.
;; Helix removes Steel components and resets editor clipping on reload.
;; Forest UI state lives in Scheme globals, so recreate components when active.
(define (forest-restore!)
  (when *forest-active*
    (pop-last-component-by-name! "forest-fg")
    (pop-last-component-by-name! "forest-bg")
    (push-component! (forest-make-bg-component))
    (when *forest-focused*
      (push-component! (forest-make-fg-component)))
    (helix.redraw)))

(define (forest-snacks-open!)
  (cond
    [(not *forest-active*)
     (set! *forest-active* #t)
     (set! *forest-focused* #t)
     (set! *forest-cursor* 0)
     (set! *forest-window-start* 0)
     (set! *forest-query* "")
     (set! *forest-search-results* '())
     (set! *forest-typing?* #f)
     (forest-scan-git-ignored! (helix-find-workspace))
     (forest-reveal-current-file!)
     ;; the full-repo scan for search is deferred to forest-enter-search!
     ;; (the first time `/` is actually pressed) instead of paid here
     ;; unconditionally - that's the one that made opening feel slow
     (push-component! (forest-make-bg-component))
     (push-component! (forest-make-fg-component))]

    [*forest-focused*
     (forest-switch-to-editor!)]

    [else
     ;; re-focusing doesn't rescan git-ignored state: that's a synchronous
     ;; `git status` subprocess, pricey on larger repos, and the ignored
     ;; set essentially never changes just from switching focus back and
     ;; forth. R re-runs it explicitly when it's actually needed.
     (set! *forest-focused* #t)
     (forest-reveal-current-file!)
     ;; Rebuild components if they were lost (e.g. after :config-reload).
     (pop-last-component-by-name! "forest-fg")
     (pop-last-component-by-name! "forest-bg")
     (push-component! (forest-make-bg-component))
     (push-component! (forest-make-fg-component))]))

(define *forest-mini-min-w* 14)
(define *forest-mini-max-w* 40)
(define *forest-mini-min-h* 3)
(define *forest-mini-max-h* 24)
(define *forest-mini-gap* 0)
(define *forest-mini-margin* 1)

(define *forest-mini-stack* '()) ; list of columns, oldest first and active last

(struct ForestMiniColumn (path entries cursor))

(define (forest-mini-list-dir path)
  (define children
    (filter (lambda (p)
              (define name (file-name p))
              (not (or (hashset-contains? *forest-ignore-set* name)
                       (and (not *forest-show-hidden*) (forest-dotfile? name))
                       (and (not *forest-show-git-ignored*) (forest-git-ignored? p)))))
            (with-handler (lambda (_) '()) (read-dir path))))
  (map (lambda (p) (cons p (file-name p))) (forest-sort-entries children)))

(define (forest-mini-cursor col) (unbox (ForestMiniColumn-cursor col)))
(define (forest-mini-set-cursor! col v) (set-box! (ForestMiniColumn-cursor col) v))

(define (forest-mini-last lst)
  (if (null? (cdr lst)) (car lst) (forest-mini-last (cdr lst))))

(define (forest-mini-drop-last lst)
  (if (null? (cdr lst)) '() (cons (car lst) (forest-mini-drop-last (cdr lst)))))

(define (forest-mini-active-column) (forest-mini-last *forest-mini-stack*))

(define (forest-mini-current-entry)
  (define col (forest-mini-active-column))
  (define entries (ForestMiniColumn-entries col))
  (and (not (null? entries)) (list-ref entries (forest-mini-cursor col))))

(define (forest-mini-move! delta)
  (define col (forest-mini-active-column))
  (define n (length (ForestMiniColumn-entries col)))
  (when (> n 0)
    (forest-mini-set-cursor! col (max 0 (min (- n 1) (+ (forest-mini-cursor col) delta))))))

(define (forest-mini-close!)
  (set! *forest-active* #f)
  (pop-last-component-by-name! "forest-mini"))

;; enters a directory cascades a new column to the side or opens a file
(define (forest-mini-enter!)
  (define entry (forest-mini-current-entry))
  (cond
    [(not entry) event-result/consume]
    [(is-dir? (car entry))
     (set! *forest-mini-stack*
           (append *forest-mini-stack*
                   (list (ForestMiniColumn (car entry) (forest-mini-list-dir (car entry)) (box 0)))))
     event-result/consume]
    [(is-file? (car entry))
     (define path (car entry))
     (forest-mini-close!)
     (enqueue-thread-local-callback (lambda () (helix.open path)))
     event-result/close]
    [else event-result/consume]))

;; steps back to the parent column
(define (forest-mini-back!)
  (when (> (length *forest-mini-stack*) 1)
    (set! *forest-mini-stack* (forest-mini-drop-last *forest-mini-stack*))))

;; rebuilds the active column in place after a create/rename/delete
;; keeping the cursor in bounds
(define (forest-mini-refresh-active!)
  (define col (forest-mini-active-column))
  (define new-entries (forest-mini-list-dir (ForestMiniColumn-path col)))
  (define new-cursor (max 0 (min (forest-mini-cursor col) (- (length new-entries) 1))))
  (set! *forest-mini-stack*
        (append (forest-mini-drop-last *forest-mini-stack*)
                (list (ForestMiniColumn (ForestMiniColumn-path col) new-entries (box new-cursor))))))

;; refesh after toggle
(define (forest-mini-refresh-all!)
  (set! *forest-mini-stack*
        (map (lambda (col)
               (define new-entries (forest-mini-list-dir (ForestMiniColumn-path col)))
               (define new-cursor (max 0 (min (forest-mini-cursor col) (- (length new-entries) 1))))
               (ForestMiniColumn (ForestMiniColumn-path col) new-entries (box new-cursor)))
             *forest-mini-stack*)))

(set! *forest-refresh-mini-fn* forest-mini-refresh-all!)

(define (forest-mini-index-of lst target)
  (let loop ([l lst] [i 0])
    (cond
      [(null? l) #f]
      [(equal? (car l) target) i]
      [else (loop (cdr l) (+ i 1))])))

;; path segments below root
(define (forest-mini-relative-components root path)
  (define prefix (string-append root (path-separator)))
  (if (and (>= (string-length path) (string-length prefix))
           (equal? (substring path 0 (string-length prefix)) prefix))
      (split-many (substring path (string-length prefix) (string-length path)) (path-separator))
      '()))

;; cascades a column per ancestor from root down to path
(define (forest-mini-build-stack-for root path)
  (let loop ([dir root] [comps (forest-mini-relative-components root path)] [acc '()])
    (define entries (forest-mini-list-dir dir))
    (cond
      [(null? comps) (reverse (cons (ForestMiniColumn dir entries (box 0)) acc))]
      [else
       (define idx (forest-mini-index-of (map cdr entries) (car comps)))
       (define col (ForestMiniColumn dir entries (box (if idx idx 0))))
       (if (and idx (pair? (cdr comps)))
           (loop (car (list-ref entries idx)) (cdr comps) (cons col acc))
           (reverse (cons col acc)))])))

;; expands ancestors down to whatever file the editor has focused
(define (forest-mini-reveal-current-file!)
  (define root (helix-find-workspace))
  (define path (editor-document->path (editor->doc-id (editor-focus))))
  (if (string? path)
      (forest-mini-build-stack-for root path)
      (list (ForestMiniColumn root (forest-mini-list-dir root) (box 0)))))

;; flat recursive file list for search, independent of the cascaded columns
(define (forest-mini-scan-files root)
  (define prefix (string-append root (path-separator)))
  (define acc '())
  (define (walk dir)
    (for-each
     (lambda (p)
       (define name (file-name p))
       (unless (or (hashset-contains? *forest-ignore-set* name)
                   (and (not *forest-show-hidden*) (forest-dotfile? name))
                   (and (not *forest-show-git-ignored*) (forest-git-ignored? p)))
         (if (is-dir? p) (walk p) (set! acc (cons p acc)))))
     (with-handler (lambda (_) '()) (read-dir dir))))
  (walk root)
  (sort (map (lambda (p) (substring p (string-length prefix) (string-length p))) acc) string<?))

;; panels grow and shrink with their own content with safe bound clamping
(define (forest-mini-longest-name entries)
  (let loop ([lst entries] [best 0])
    (if (null? lst) best (loop (cdr lst) (max best (string-length (cdr (car lst))))))))

(define *forest-mini-width-boost* 0)

(define (forest-mini-col-width entries)
  (min *forest-mini-max-w* (max *forest-mini-min-w* (+ (forest-mini-longest-name entries) 4 *forest-mini-width-boost*))))

(define (forest-mini-col-height count max-h)
  (min max-h (max *forest-mini-min-h* count)))

;; no explicit redraw, consuming the event already re-renders
(define (forest-mini-wider!)
  (set! *forest-mini-width-boost* (min 40 (+ *forest-mini-width-boost* 4))))

(define (forest-mini-narrower!)
  (set! *forest-mini-width-boost* (max (- *forest-mini-min-w*) (- *forest-mini-width-boost* 4))))

;; centers the cursor within a column's visible window
(define (forest-mini-window-start cursor count height)
  (define max-start (max 0 (- count height)))
  (max 0 (min max-start (- cursor (quotient height 2)))))

(define *forest-mini-preview-max-lines* 200)
(define *forest-mini-preview-min-w* 15)
(define *forest-mini-preview-max-w* 70)

(define (forest-mini-preview-lines path max-lines)
  (with-handler
    (lambda (_) (list "(unable to preview)"))
    (let* ([p (open-input-file path)]
           [content (read-port-to-string p)])
      (close-input-port p)
      (forest-take (split-many content "\n") max-lines))))

(define (forest-mini-longest-line lines cap)
  (let loop ([lst lines] [best 0])
    (if (null? lst) best (loop (cdr lst) (max best (min cap (string-length (car lst))))))))

(define (forest-mini-preview)
  (define entry (forest-mini-current-entry))
  (cond
    [(not entry) (list 'empty #f)]
    [(is-dir? (car entry)) (list 'dir (forest-mini-list-dir (car entry)))]
    [(is-file? (car entry)) (list 'file (forest-mini-preview-lines (car entry) *forest-mini-preview-max-lines*))]
    [else (list 'empty #f)]))

(define (forest-mini-prompt-create!)
  (define col (forest-mini-active-column))
  (define base (string-append (ForestMiniColumn-path col) (path-separator)))
  (enqueue-thread-local-callback
   (lambda ()
     (forest-show-modal!
      'input
      "New"
      (string-append "New (end with " (path-separator) " for dir): ")
      (forest-relpath base)
      (lambda (name)
        (define full (string-append (helix-find-workspace) (path-separator) name))
        (with-handler
          (lambda (err) (forest-error (string-append "create failed: " (error-object-message err))))
          (begin
            (if (ends-with? name (path-separator))
                (forest-run-mkdir-p! full)
                (begin
                  (helix.vsplit-new)
                  (helix.open full)
                  (helix.write full)
                  (helix.quit)))
            (forest-info (string-append "created " name))))
        (enqueue-thread-local-callback forest-mini-refresh-active!))))))

(define (forest-mini-prompt-rename!)
  (define entry (forest-mini-current-entry))
  (when entry
    (define path (car entry))
    (define name (file-name path))
    (define dir (trim-end-matches path (string-append (path-separator) name)))
    (enqueue-thread-local-callback
     (lambda ()
       (forest-show-modal!
        'input
        "Rename"
        "Rename: "
        name
        (lambda (new-name)
          (when (and (not (equal? new-name "")) (not (equal? new-name name)))
            (with-handler
              (lambda (err) (forest-error (string-append "rename failed: " (error-object-message err))))
              (begin
                (forest-run-mv! path (string-append dir (path-separator) new-name))
                (forest-info (string-append "renamed " name " -> " new-name))))
            (enqueue-thread-local-callback forest-mini-refresh-active!))))))))

(define (forest-mini-prompt-delete!)
  (define entry (forest-mini-current-entry))
  (when entry
    (define path (car entry))
    (define name (file-name path))
    (define kind (if (is-dir? path) "directory" "file"))
    (enqueue-thread-local-callback
     (lambda ()
       (forest-show-modal!
        'confirm
        "Delete"
        (string-append "Delete " kind " '" name "'?")
        ""
        (lambda (confirmed?)
          (when confirmed?
            (with-handler
              (lambda (err) (forest-error (string-append "delete failed: " (error-object-message err))))
              (begin
                (if (is-dir? path)
                    (delete-directory! path) ; only works if empty
                    (delete-file! path))
                (forest-info (string-append "deleted " name))))
            (enqueue-thread-local-callback forest-mini-refresh-active!))))))))

;; searches the whole workspace and re-cascades the stack to the match
(define (forest-mini-prompt-search!)
  (define root (helix-find-workspace))
  (enqueue-thread-local-callback
   (lambda ()
     (forest-show-modal!
      'input
      "Search"
      "Search: "
      ""
      (lambda (query)
        (unless (equal? query "")
          (define matches (fuzzy-match query (forest-mini-scan-files root)))
          (if (null? matches)
              (forest-error (string-append "no matches for '" query "'"))
              (set! *forest-mini-stack*
                    (forest-mini-build-stack-for root (string-append root (path-separator) (car matches)))))))))))

(struct ForestMiniState ())

(define (forest-mini-render-entries frame x y0 w h entries ws cursor active?
                               text-style hl-style dir-style dim-style)
  (if (null? entries)
      (frame-set-string! frame x y0 (forest-truncate "(empty)" w) dim-style)
      (let iloop ([items (forest-take (forest-drop entries ws) h)] [row 0])
        (unless (or (null? items) (>= row h))
          (define e (car items))
          (define idx (+ ws row))
          (define dir? (is-dir? (car e)))
          (define hl? (and active? (= idx cursor)))
          (define icon (if dir? (glyph-dir-icon (cdr e)) (glyph-icon (cdr e))))
          (define icon-color (if dir? (glyph-dir-color (cdr e)) (glyph-color (cdr e))))
          (define row-style (cond [hl? hl-style] [dir? dir-style] [else text-style]))
          (define name (string-append (cdr e) (if dir? (path-separator) "")))
          (define icon-w (string-length icon))
          (define name-x (+ x icon-w 1))
          (define avail (max 0 (- w icon-w 1)))
          (define y (+ y0 row))
          (when hl? (frame-set-string! frame x y (make-string w #\space) hl-style))
          (frame-set-string! frame x y icon (glyph-style icon-color #:base row-style))
          (frame-set-string! frame name-x y (forest-truncate name avail) row-style)
          (iloop (cdr items) (+ row 1))))))

;; file-preview panel in plain text
(define (forest-mini-render-lines frame x y0 w h lines style)
  (let iloop ([items (forest-take lines h)] [row 0])
    (unless (or (null? items) (>= row h))
      (frame-set-string! frame x (+ y0 row) (forest-truncate (car items) w) style)
      (iloop (cdr items) (+ row 1)))))

(define (forest-mini-render state rect frame)
  (define sw (area-width rect))
  (define sh (area-height rect))
  (define max-h (min *forest-mini-max-h* (max *forest-mini-min-h* (- sh 4))))

  (define bg-style (theme-scope-ref "ui.background"))
  (define text-style (theme-scope-ref "ui.text"))
  (define hl-style (theme-scope-ref "ui.menu.selected"))
  (define dir-style (style-fg (theme-scope-ref "ui.text") Color/Blue))
  (define dim-style (style-with-dim (theme-scope-ref "ui.text")))
  (define border-style (style-with-bold (theme-scope-ref "ui.statusline.normal")))

  (define active-col (forest-mini-active-column))

  (define col-specs
    (map (lambda (col)
           (define entries (ForestMiniColumn-entries col))
           (list 'col col (forest-mini-col-width entries) (forest-mini-col-height (length entries) max-h)))
         *forest-mini-stack*))

  (define preview (forest-mini-preview))
  (define preview-kind (car preview))
  (define preview-data (cadr preview))
  (define preview-spec
    (cond
      [(equal? preview-kind 'dir)
       (list 'preview-dir preview-data
             (forest-mini-col-width preview-data) (forest-mini-col-height (length preview-data) max-h))]
      [(equal? preview-kind 'file)
       (list 'preview-file preview-data
             (min *forest-mini-preview-max-w*
                  (max *forest-mini-preview-min-w*
                       (+ (forest-mini-longest-line preview-data *forest-mini-preview-max-w*) 4 *forest-mini-width-boost*)))
             (forest-mini-col-height (length preview-data) max-h))]
      [else (list 'preview-empty #f *forest-mini-min-w* *forest-mini-min-h*)]))

  (define all-specs (append col-specs (list preview-spec)))

  (define (total-width specs)
    (+ (apply + (map (lambda (s) (+ (list-ref s 2) 2)) specs))
       (* *forest-mini-gap* (max 0 (- (length specs) 1)))))

  ;; drop the oldest ancestor columns first if the stack is wider than the screen
  (define (fit specs)
    (if (or (<= (total-width specs) (- sw 2)) (<= (length specs) 2))
        specs
        (fit (cdr specs))))
  (define visible (fit all-specs))

  ;; anchor at a top corner
  (define x0 (if (equal? *forest-side* 'right)
                 (max 0 (- sw (total-width visible) *forest-mini-margin*))
                 *forest-mini-margin*))
  (define y0 *forest-mini-margin*)

  (let loop ([lst visible] [x x0])
    (unless (null? lst)
      (define spec (car lst))
      (define kind (list-ref spec 0))
      (define w (list-ref spec 2))
      (define h (list-ref spec 3))
      (define pw (+ w 2))
      (define ph (+ h 2))
      (define panel-area (area x y0 pw ph))
      (define cx (+ x 1))
      (define cy (+ y0 1))

      (buffer/clear-with frame panel-area bg-style)
      (block/render frame panel-area (make-block bg-style border-style "all" "rounded"))

      (cond
        [(equal? kind 'col)
         (define col (list-ref spec 1))
         (define entries (ForestMiniColumn-entries col))
         (define cursor (forest-mini-cursor col))
         (define active? (equal? col active-col))
         (define ws (forest-mini-window-start cursor (length entries) h))
         (forest-mini-render-entries frame cx cy w h entries ws cursor active?
                                text-style hl-style dir-style dim-style)]
        [(equal? kind 'preview-dir)
         (forest-mini-render-entries frame cx cy w h (list-ref spec 1) 0 -1 #f
                                text-style hl-style dir-style dim-style)]
        [(equal? kind 'preview-file)
         (forest-mini-render-lines frame cx cy w h (list-ref spec 1) dim-style)]
        [else
         (frame-set-string! frame cx cy (forest-truncate "(empty)" w) dim-style)])

      (loop (cdr lst) (+ x pw *forest-mini-gap*)))))

(define (forest-mini-handle-event state event)
  (define ch (key-event-char event))
  (cond
    ;; do not register keys when doing new/rename
    [*forest-modal-open?* event-result/ignore]
    [(key-event-down? event) (forest-mini-move! 1) event-result/consume]
    [(key-event-up? event) (forest-mini-move! -1) event-result/consume]
    [(and (char? ch) (equal? ch #\j)) (forest-mini-move! 1) event-result/consume]
    [(and (char? ch) (equal? ch #\k)) (forest-mini-move! -1) event-result/consume]

    [(or (key-event-right? event) (key-event-enter? event) (and (char? ch) (equal? ch #\l)))
     (forest-mini-enter!)]
    [(or (key-event-left? event) (and (char? ch) (equal? ch #\h)))
     (forest-mini-back!)
     event-result/consume]

    [(or (key-event-escape? event) (and (char? ch) (equal? ch #\q)))
     (forest-mini-close!)
     event-result/close]

    [(and (char? ch) (equal? ch #\n)) (forest-mini-prompt-create!) event-result/consume]
    [(and (char? ch) (equal? ch #\r)) (forest-mini-prompt-rename!) event-result/consume]
    [(and (char? ch) (equal? ch #\d)) (forest-mini-prompt-delete!) event-result/consume]
    [(and (char? ch) (equal? ch #\R)) (forest-mini-refresh-active!) event-result/consume]
    [(and (char? ch) (equal? ch #\/)) (forest-mini-prompt-search!) event-result/consume]

    [(and (char? ch) (equal? ch #\.)) (forest-toggle-hidden!) event-result/consume]
    [(and (char? ch) (equal? ch #\i)) (forest-toggle-git-ignored!) event-result/consume]

    [(and (char? ch) (or (equal? ch #\+) (equal? ch #\=))) (forest-mini-wider!) event-result/consume]
    [(and (char? ch) (equal? ch #\-)) (forest-mini-narrower!) event-result/consume]

    [else event-result/consume]))

(define (forest-mini-make-component)
  (new-component! "forest-mini" (ForestMiniState) forest-mini-render (hash "handle_event" forest-mini-handle-event)))

(define (forest-mini-open!)
  (cond
    [(not *forest-active*)
     (forest-scan-git-ignored! (helix-find-workspace))
     (set! *forest-mini-stack* (forest-mini-reveal-current-file!))
     (set! *forest-active* #t)
     (push-component! (forest-mini-make-component))]
    [else (forest-mini-close!)]))

;;@doc
;; Open the file tree
(define (forest-open)
  (if (equal? *forest-style* 'mini)
      (forest-mini-open!)
      (forest-snacks-open!)))
