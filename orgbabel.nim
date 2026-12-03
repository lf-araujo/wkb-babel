## wkb-babel in the editor: org-babel for wkbenchless. C-c C-c runs the src
## block at the cursor in its language's session and writes its #+RESULTS
## below it (a placeholder line while it runs; the editor stays responsive);
## run-all, run-stale (make-style, from the content hashes), the block after
## its stale dependencies, `:cache yes` (R objects kept in .wkb-cache/),
## figures (`:file`, fetched back from a remote session), and R dependency
## inference. Over the control socket: `blocks`, `run-block`, `run-all`,
## `run-stale`, `infer-deps`.
##
## The parsing, hashes, run settings, drivers and #+RESULTS forms are the
## library half (src/wkbbabel/), which Cartouche's Reproduce uses to rerun a
## notebook exactly as it was run here.

import std/[strutils, tables, os, osproc, tempfiles, sets, algorithm, sequtils, times]
import wkbcore
const cacheDirective = "#%cache "
  ## first line of a `:cache yes` nimteractive block: the session keeps its
  ## values under that key (wkbenchless nimsession; older editors run it as a comment)
import wkbproc                # runCmd: a missing tool is exit 127, never a crash
import wkbbabel/[blocks, settings, results]
export blocks, settings, results    # extensions (wkb-export) use the block table and its parts

type
  BlockRunKind = enum brBlock, brCacheLoad, brFetch
  BlockRun = ref object
    ## What a queued job is for: a block whose results replace `placeholder`
    ## in the buffer `filePath`, a cache load, or a figure fetch.
    kind: BlockRunKind
    filePath, placeholder, fileOut, localPath, hash: string
    rawResults, drawerResults: bool
    freshKey: string   ## "lang/session" the block is fresh in, when that is not
                       ## the job's session (a command block runs in bash)
    command: bool      ## a command block: a failed run shows its error, not a link

var gRuns: Table[int, BlockRun]     ## job id -> what it is for

# -- dependency inference (R) ---------------------------------------------------
# Static, from R's own parser: which top-level names a block assigns (not inside
# function bodies) and which free names it reads (codetools::findGlobals, both
# variables and functions). A block depends on the LATEST earlier block in the
# same session that assigns a name it reads. NSE column names (dplyr) can
# create false edges when they coincide with an assigned name; `assign()` with a
# computed name or `get()` are invisible -- the header stays editable.

const rAssignedFn* = """
lhs_name <- function(l) { while (is.call(l)) l <- l[[2]]; if (is.name(l)) as.character(l) else if (is.character(l)) l else NULL }
assigned <- function(ex) {
  out <- character()
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    fn <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
    if (fn == "function") return(invisible())
    if (fn %in% c("<-", "=", "<<-") && length(e) >= 2) out <<- c(out, lhs_name(e[[2]]))
    if (fn == "assign" && length(e) >= 2 && is.character(e[[2]])) out <<- c(out, e[[2]])
    if (length(e) >= 2) for (i in 2:length(e)) tryCatch(walk(e[[i]]), error = function(err) NULL)
  }
  for (e in ex) walk(e)
  unique(out)
}
"""

const inferScript = rAssignedFn & """
used <- function(ex) {
  f <- function() NULL
  body(f) <- as.call(c(as.name("{"), as.list(ex)))
  g <- codetools::findGlobals(f, merge = FALSE)
  unique(c(g$variables, g$functions))
}
for (p in commandArgs(trailingOnly = TRUE)) {
  ex <- tryCatch(parse(p, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex)) { cat(basename(p), "\tPARSE-ERROR\t\n", sep = ""); next }
  cat(basename(p), "\t", paste(assigned(ex), collapse = ","), "\t",
      paste(used(ex), collapse = ","), "\n", sep = "")
}
"""

type SymInfo* = tuple[assigned, used: seq[string]; ok: bool]

proc rSymbols*(bodies: seq[string]; err: var string): seq[SymInfo] =
  ## Assigned/used names of each R body, via one Rscript call.
  result = newSeq[SymInfo](bodies.len)
  let dir = createTempDir("wkbdeps-", "")
  defer: removeDir(dir)
  var files: seq[string]
  for i, b in bodies:
    let f = dir / ("b" & $i & ".R")
    writeFile(f, b)
    files.add quoteShell(f)
  writeFile(dir / "infer.R", inferScript)
  let (outp, code) = runCmd("Rscript --vanilla " & quoteShell(dir / "infer.R") & " " &
                               files.join(" "))
  if code != 0:
    err = "Rscript failed: " & outp.strip()
    return
  for ln in outp.splitLines():
    let f = ln.split('\t')
    if f.len < 3 or not f[0].startsWith("b"): continue
    let i = try: parseInt(f[0][1 .. ^3]) except ValueError: -1   # "b12.R"
    if i < 0 or i >= bodies.len: continue
    if f[1] == "PARSE-ERROR": continue
    result[i] = (f[1].split(',').filterIt(it.len > 0), f[2].split(',').filterIt(it.len > 0), true)

proc inferDepends*(blocks: seq[BlockInfo]; syms: seq[SymInfo]; langs: openArray[string]): seq[seq[int]] =
  ## For each block, the indices of the earlier blocks (same language + session)
  ## that last assigned a name it reads. `syms` is indexed like `blocks`.
  result = newSeq[seq[int]](blocks.len)
  var lastDef: Table[string, int]            # session-key & "\0" & name -> block
  for i, b in blocks:
    if b.lang notin langs or not syms[i].ok: continue
    let sk = b.lang & "/" & b.session & "\0"
    var deps: seq[int]
    for s in syms[i].used:
      if lastDef.hasKey(sk & s):
        let j = lastDef[sk & s]
        if j != i and j notin deps: deps.add j
    deps.sort()
    result[i] = deps
    for s in syms[i].assigned: lastDef[sk & s] = i

proc suggestName*(b: BlockInfo; sym: SymInfo; taken: HashSet[string]): string =
  ## A readable, unique `#+name:` for an unnamed block: its first assigned
  ## symbol, else "block-<n>".
  var base = ""
  for s in sym.assigned:
    var c = ""
    for ch in s:
      c.add(if ch.isAlphaNumeric or ch in {'_', '-'}: ch else: '-')
    if c.len > 0 and c[0] != '.': base = c; break
  if base.len == 0: base = "block-" & $(b.idx + 1)
  result = base
  var n = 2
  while result in taken:
    result = base & "-" & $n
    inc n

# -- running blocks ---------------------------------------------------------

const runningPrefix* = ": [running: job "   ## placeholder line while a block runs

proc replacePlaceholder(ed: var SynEdit; placeholder: string;
                        repl: seq[string]): bool =
  ## Swap the unique placeholder line for `repl`, keeping the cursor on the same
  ## text (lines below the placeholder shift by the size difference).
  let total = ed.getLineCount()
  var idx = -1
  for i in 0 ..< total:
    if ed.getLineText(i) == placeholder: idx = i; break
  if idx < 0: return false
  let curLine = ed.currentLine
  let curCol = ed.currentCol
  var lines: seq[string]
  for i in 0 ..< idx: lines.add ed.getLineText(i)
  lines.add repl
  for i in idx + 1 ..< total: lines.add ed.getLineText(i)
  ed.setText(lines.join("\n"))
  let line = if curLine > idx: curLine + repl.len - 1 else: curLine
  ed.gotoLine(min(line, ed.getLineCount() - 1) + 1, curCol)
  ed.markChanged()
  true

proc blockTable*(app: App): seq[BlockInfo] =
  ## The buffer's org src blocks with names, dependencies and current hashes
  ## (document `header-args` defaults included, as babel applies them).
  var lines: seq[string]
  var defaults: Table[string, seq[string]]
  for i in 0 ..< app.ed.getLineCount():
    let ln = app.ed.getLineText(i)
    lines.add ln
    let low = strutils.strip(ln).toLowerAscii
    if low.startsWith("#+begin_src"):
      let t = strutils.splitWhitespace(low)
      if t.len >= 2 and not defaults.hasKey(t[1]): defaults[t[1]] = headerArgTokens(app, t[1])
  result = parseBlocks(lines, defaults)
  discard computeHashes(result)

proc blockAtLine*(blocks: seq[BlockInfo]; line: int): int =
  ## Index of the block whose begin_src..end_src span holds 0-based `line`, or -1.
  for b in blocks:
    if line >= b.header and line <= b.endLine: return b.idx
  -1

proc isFresh*(app: App; b: BlockInfo): bool =
  ## Up to date: its results came from this exact code (and dependencies) AND it
  ## has run successfully in the live session, so its objects exist there.
  b.storedHash.len > 0 and b.storedHash == b.hash and
    b.hash in app.ranIn.getOrDefault(b.lang & "/" & b.session)

proc hasErrorOutput*(outp: string): bool = "\nError" in ("\n" & outp)

proc cacheDir*(app: App): string =
  ## Where `:cache yes` R blocks keep their objects: .wkb-cache/ next to the file.
  if app.filePath.len > 0: parentDir(absolutePath(app.filePath)) / ".wkb-cache"
  else: getTempDir() / "wkb-cache"

proc rStr(s: string): string =
  ## An R string literal.
  "\"" & s.replace("\\", "\\\\").replace("\"", "\\\"") & "\""

proc rSaveSnippet(srcFile, rdata: string): string =
  ## Appended to a `:cache yes` R block: save every object the block assigns
  ## (found from its parse tree, as the dependency inference does) so a later
  ## cache hit can restore them instead of re-running -- e.g. after a crash.
  "local({\n" & rAssignedFn & "\n  .wkb_nm <- intersect(assigned(parse(" & rStr(srcFile) &
    ", keep.source = FALSE)), ls(globalenv(), all.names = TRUE))\n" &
    "  save(list = .wkb_nm, envir = globalenv(), file = " & rStr(rdata) & ")\n})\n"


proc noteRan(app: var App; aj: AppJob) =
  ## A block's code ran without errors in this session: it is fresh there.
  let run = gRuns.getOrDefault(aj.job.id)
  if run.isNil or run.hash.len == 0 or aj.job.state != jsDone or hasErrorOutput(aj.job.output): return
  let key = if run.freshKey.len > 0: run.freshKey else: aj.sessKey
  app.ranIn.mgetOrPut(key, initHashSet[string]()).incl run.hash


proc finishBabelJob*(app: var App; aj: var AppJob) =
  ## Write a finished block's results into its buffer -- the active one or a
  ## background buffer (the user may have switched files while it ran).
  # A REPL on a real terminal (a remote tmux pane, say) colours its output --
  # tibbles via pillar/cli -- and those escapes must not land in #+RESULTS.
  let run = gRuns.getOrDefault(aj.job.id)
  if run.isNil:
    aj.applied = true
    return
  let outp = cleanOutput(aj.job.output)
  let failed = run.command and hasErrorOutput(outp)
  let repl = if failed: resultLines(outp, "", false)   # the error, not a link to no picture
             else: resultLines(outp, run.fileOut, run.rawResults, run.drawerResults)
  var placed = false
  if app.filePath == run.filePath:
    placed = replacePlaceholder(app.ed, run.placeholder, repl)
  else:
    for i in 0 ..< app.buffers.len:
      if app.buffers[i].filePath == run.filePath:
        placed = replacePlaceholder(app.buffers[i].ed, run.placeholder, repl)
        break
  aj.applied = true
  app.lastBlockOutput = outp
  let what = "job " & $aj.job.id & " (" & aj.label & ")"
  app.msg =
    if not placed: what & " finished, but its results placeholder is gone"
    elif aj.job.state == jsInterrupted: what & " interrupted"
    else: "babel: ran " & what
  app.runHooks("after-babel")

const fetchTag = "WKBIMG"

proc fetchDone(app: var App; aj: var AppJob)

proc queueFetch(app: var App; aj: AppJob) =
  ## A figure block that ran in a REMOTE R session wrote its :file on the host;
  ## the [[file:...]] link points here. Bring the bytes back through the same
  ## session (hex on one line) -- a scp would need another ssh channel, and the
  ## host may refuse one (sessions per connection are capped).
  let run = gRuns.getOrDefault(aj.job.id)
  if run.isNil or run.fileOut.len == 0 or '@' notin aj.sessKey or not aj.sessKey.startsWith("r/"): return
  if hasErrorOutput(aj.job.output) or not app.sessions.hasKey(aj.sessKey): return
  let s = app.sessions[aj.sessKey]
  if s == nil or not s.pty.alive: return
  let f = run.fileOut.replace("\\", "\\\\").replace("\"", "\\\"")
  # hex in 4 KB lines: one huge line is hard on the live pane that shows it
  let code = "local({ f <- \"" & f & "\"; if (!file.exists(f)) cat(\"" & fetchTag &
    " missing\\n\") else { b <- readBin(f, \"raw\", file.size(f)); cat(\"" & fetchTag &
    "\", length(b), \"\\n\"); h <- sprintf(\"%02x\", as.integer(b)); " &
    "for (i in seq(1, length(h), by = 2048)) cat(paste(h[i:min(i + 2047, length(h))], " &
    "collapse = \"\"), \"\\n\", sep = \"\") } })\n"
  let j = s.submit(code)
  let base = if run.filePath.len > 0: run.filePath.parentDir else: getCurrentDir()
  gRuns[j.id] = BlockRun(kind: brFetch, filePath: run.filePath,
                         localPath: (if run.fileOut.isAbsolute: run.fileOut else: base / run.fileOut))
  app.jobs.add AppJob(kind: jkTask, job: j, sessKey: aj.sessKey,
                      label: "fetch " & run.fileOut, fromCtl: aj.fromCtl, onDone: fetchDone)

proc finishFetch(app: var App; aj: AppJob) =
  ## Decode a fetch job's hex line and write the file locally.
  let run = gRuns.getOrDefault(aj.job.id)
  if run.isNil: return
  let outp = aj.job.output
  let at = outp.find(fetchTag & " ")
  var ok = false
  if at >= 0:
    let parts = outp[at + fetchTag.len + 1 .. ^1].splitWhitespace()
    if parts.len >= 2 and parts[0] != "missing":
      try:
        let n = parseInt(parts[0])
        let bytes = parseHexStr(parts[1 .. ^1].join(""))
        if bytes.len == n:
          createDir(run.localPath.parentDir)
          writeFile(run.localPath, bytes)
          ok = true
      except CatchableError: discard
  app.msg = (if ok: "fetched " else: "could not fetch ") & run.localPath.extractFilename &
            (if ok: "" else: " from the session's host")


proc fetchDone(app: var App; aj: var AppJob) =
  aj.applied = true
  finishFetch(app, aj)
  gRuns.del aj.job.id

proc blockDone(app: var App; aj: var AppJob) =
  ## A block's run finished (or was interrupted): its results into the buffer,
  ## and a remote figure fetched back.
  noteRan(app, aj)
  finishBabelJob(app, aj)
  if aj.job.state == jsDone: queueFetch(app, aj)
  gRuns.del aj.job.id

proc cacheLoadDone(app: var App; aj: var AppJob) =
  aj.applied = true
  noteRan(app, aj)
  app.msg = "job " & $aj.job.id & " (" & aj.label & ") " &
            (if hasErrorOutput(aj.job.output): "failed" else: "restored cached objects")
  gRuns.del aj.job.id

proc babelExecuteImpl(app: var App; force: bool) =
  ## C-c C-c: queue the src block at the cursor. `force` ignores `:cache yes`.
  let total = app.ed.getLineCount()
  let cur = app.ed.currentLine
  var b = -1
  var header = ""
  var isRmd = false
  for i in countdown(cur, 0):
    let low = strutils.strip(app.ed.getLineText(i)).toLowerAscii
    if low.startsWith("#+begin_src"):
      b = i; header = strutils.strip(app.ed.getLineText(i)); break
    if low.startsWith("```"):
      # Rmd chunk opener: ```{r ...} (or a closing ``` that ends the chunk).
      # Match on the opener line itself too (cursor on the fence), but a plain
      # ``` above the cursor means we're not inside an R chunk.
      if "{r" in low or "{r," in low or low.startsWith("```{r"):
        b = i; header = strutils.strip(app.ed.getLineText(i)); isRmd = true; break
      elif i < cur:
        break   # a plain ``` fence above the cursor: not inside an R chunk
    if low.startsWith("#+end_src") and i < cur: break
  if b < 0: app.msg = "not in a src block"; return
  var e = -1
  for i in b + 1 ..< total:
    let low = strutils.strip(app.ed.getLineText(i)).toLowerAscii
    if (if isRmd: low.startsWith("```") else: low.startsWith("#+end_src")):
      e = i; break
  if e < 0 or cur > e: app.msg = "not in a src block"; return

  let hdr = strutils.splitWhitespace(header)
  var lang = if hdr.len >= 2: hdr[1] else: ""
  if isRmd:
    # Rmd chunk header is ```{r ...}; the language is the token after the brace.
    lang = "r"
  # :session / :ssh / :dir / :file and its device, :results raw/drawer -- the
  # block header first, then #+header: lines, then document defaults (wkb-babel)
  var docLines: seq[string]
  for i in 0 ..< total: docLines.add app.ed.getLineText(i)
  let st = blockSettings(docLines, b, isRmd)
  var sessName = st.session
  let host = st.host
  let dir = st.dir
  let meth = st.meth
  let fileOut = st.fileOut
  let rawResults = st.rawResults
  let drawerResults = st.drawerResults
  if host.len > 0 and '@' notin sessName:
    sessName = sessName & "@" & host
    if meth.len > 0:
      if not gRemoteMethods.hasKey(meth):
        app.msg = "no remote method '" & meth & "' (defineRemoteMethod in your config)"; return
      sessName.add "|" & meth
  if host.len > 0 and not ensureSshMaster(app, host): return   # authenticate first

  var bodyLines: seq[string]
  for i in b + 1 ..< e: bodyLines.add app.ed.getLineText(i)
  # A language with no interpreter of its own (registerBlockCommand) runs as a
  # bash job: its session is bash's; the block stays in its own language.
  let viaShell = isCommandLang(lang)
  let replLang = if viaShell: "bash" else: lang
  app.curLang = replLang.toLowerAscii; app.curSession = sessName   # keys are lower-lang
  # A remote session starts in `dir` (the :dir path on the host); a local one
  # ignores it (getSession uses `dir` only for remote sessions, at creation).
  let s = getSession(app, replLang, sessName, dir)
  if s == nil:
    app.msg = if host.len > 0:
                "could not start " & lang & " on " & host &
                  " -- check that `ssh " & host & "` gives a shell (password expired? qsub rejected?)"
              else: "no session for '" & lang & "'"
    return

  # A `:file <path>` header (with graphics results) means the block draws a
  # figure: wrap the body in a graphics device so R saves it, then insert a
  # [[file:...]] link below the block instead of the raw output.
  var body = if viaShell:
               gBlockCommands[lang.toLowerAscii](dedentBody(bodyLines), st,
                 if app.filePath.len > 0: app.filePath.parentDir else: getCurrentDir())
             else: st.runCode(dedentBody(bodyLines))

  # A block whose previous run is still going keeps its placeholder: queuing it
  # again would overwrite that line and leave the first run nowhere to land.
  # Only a placeholder this editor is still waiting on counts: one left by a
  # stopped run, a crash or an earlier editor (saved to disk) has no job, so
  # the block runs and the new results replace it.
  var p = e + 1
  while p < total and strutils.strip(app.ed.getLineText(p)).len == 0: inc p
  let hasResults = p < total and
    strutils.strip(app.ed.getLineText(p)).toLowerAscii.startsWith("#+results")   # also #+RESULTS[hash]:
  if hasResults and p + 1 < total and app.ed.getLineText(p + 1).startsWith(runningPrefix):
    let ph = strutils.strip(app.ed.getLineText(p + 1))
    var live = false
    for aj in app.jobs:
      let run = gRuns.getOrDefault(aj.job.id)
      if not run.isNil and run.kind == brBlock and not aj.applied and
         run.filePath == app.filePath and strutils.strip(run.placeholder) == ph:
        live = true; break
    if live:
      app.msg = "block already running (" & ph.strip(chars = {':', ' ', '[', ']'}) & ")"
      return

  # Content hash (org blocks; Rmd chunks keep plain results): code + header args
  # + the hashes of its :depends/:var dependencies, stored in #+RESULTS[hash].
  let sessKey = replLang.toLowerAscii & "/" & sessName
  let freshKey = if viaShell: lang.toLowerAscii & "/" & sessName else: ""
  var bi: BlockInfo
  var haveInfo = false
  if not isRmd:
    for x in blockTable(app):
      if x.header == b: bi = x; haveInfo = true; break
  let isR = lang.toLowerAscii == "r"
  let isNimt = lang.toLowerAscii == "nimteractive"   # the warm Nim session (nimsession)
  let rdata = if haveInfo: cacheDir(app) / (bi.hash & ".RData") else: ""
  # `:cache yes` and unchanged since its results were made: don't re-run it.
  # If the session lacks its objects (restarted, crashed), an R block reloads
  # them from its cache file instead; one never saved there simply runs.
  if haveInfo and bi.cache and not force and hasResults and bi.storedHash == bi.hash:
    if bi.hash in app.ranIn.getOrDefault(if viaShell: freshKey else: sessKey) or not (isR or isNimt):
      app.msg = "cache hit: results up to date (babel-execute-force re-runs it)"
      return
    if isNimt:
      # the session keeps a :cache block's values itself: sent with its key, it
      # loads them (computes them only if they were never saved); its results
      # stay as they are
      let lj = s.submit(cacheDirective & bi.hash & "\n" & body)
      gRuns[lj.id] = BlockRun(kind: brCacheLoad, hash: bi.hash, filePath: app.filePath)
      app.jobs.add AppJob(kind: jkTask, job: lj, sessKey: sessKey,
                          label: "nimteractive cache load @line " & $(b + 1), fromCtl: app.ctlOrigin,
                          onDone: cacheLoadDone)
      app.lastJobIds.add lj.id
      noteCtlJob(app, sessKey)
      app.msg = "cache hit: loading the block's values (job " & $lj.id & ")"
      return
    if fileExists(rdata):
      let lj = s.submit("load(" & rStr(rdata) & ", envir = globalenv())\n")
      gRuns[lj.id] = BlockRun(kind: brCacheLoad, hash: bi.hash, filePath: app.filePath)
      app.jobs.add AppJob(kind: jkTask, job: lj, sessKey: sessKey,
                          label: "r cache load @line " & $(b + 1), fromCtl: app.ctlOrigin,
                          onDone: cacheLoadDone)
      app.lastJobIds.add lj.id
      noteCtlJob(app, sessKey)
      app.msg = "cache hit: restoring the block's objects (job " & $lj.id & ")"
      return
  if haveInfo and bi.cache and isNimt:
    body = cacheDirective & bi.hash & " run\n" & body  # run (results wanted), values kept
  if haveInfo and bi.cache and isR:
    # Keep the block's code next to its objects: the save snippet parses it to
    # find what the block assigns.
    try:
      createDir(cacheDir(app))
      let src = cacheDir(app) / (bi.hash & ".R")
      writeFile(src, dedentBody(bodyLines))
      body.add "\n" & rSaveSnippet(src, rdata)
    except CatchableError:
      app.msg = "cache: cannot write " & cacheDir(app)

  # Queue the run and return at once: the results land when the job finishes
  # (pollJobs, from the host loop), so long model fits no longer freeze the
  # editor and there is no silence timeout. Until then #+RESULTS holds a unique
  # placeholder line that finishBabelJob replaces.
  let job = s.submit(body)
  let placeholder = runningPrefix & $job.id & "]"
  var removeTo = e + 1
  if hasResults:
    inc p
    # Remove the whole previous results element, not just `:`-prefixed lines, so
    # `[[file:...]]` links and raw org tables are replaced instead of stacking.
    # Stop at a blank line, the next block/heading, or EOF.
    if p < total and strutils.strip(app.ed.getLineText(p)).toUpperAscii == ":RESULTS:":
      # a drawer: everything through its :END:, blank lines included
      var q = p + 1
      while q < total and strutils.strip(app.ed.getLineText(q)).toUpperAscii != ":END:": inc q
      if q < total: p = q + 1
    else:
      while p < total:
        let t = strutils.strip(app.ed.getLineText(p))
        if t.len == 0 or t.startsWith("#+") or t.startsWith("*"): break
        inc p
    removeTo = p

  var outLines: seq[string]
  for i in 0 .. e: outLines.add app.ed.getLineText(i)
  outLines.add ""
  outLines.add(if haveInfo: "#+RESULTS[" & bi.hash & "]:" else: "#+RESULTS:")
  outLines.add placeholder
  for i in removeTo ..< total: outLines.add app.ed.getLineText(i)

  app.ed.setText(outLines.join("\n"))
  app.ed.gotoLine(min(cur, app.ed.getLineCount() - 1) + 1, 0)   # gotoLine is 1-based
  gRuns[job.id] = BlockRun(kind: brBlock, filePath: app.filePath, placeholder: placeholder,
                           fileOut: fileOut, rawResults: rawResults, drawerResults: drawerResults,
                           hash: (if haveInfo: bi.hash else: ""),
                           freshKey: freshKey, command: viaShell)
  app.jobs.add AppJob(kind: jkTask, job: job,
                      sessKey: sessKey,
                      label: (if lang.len > 0: lang else: "?") & " block @line " & $(b + 1),
                      fromCtl: app.ctlOrigin, onDone: blockDone)
  app.lastJobIds.add job.id
  noteCtlJob(app, sessKey)
  if fileOut.len == 0:                  # textual output: show the live session pane,
    app.sessionHidden = false           # but keep typing in the editor while it runs
  app.msg = "babel: queued " & (if lang.len > 0: lang else: "?") & " block (job " &
            $job.id & ")"

proc babelExecute*(app: var App) =
  ## Run the src block at the cursor (C-c C-c) in its session. The run is
  ## queued and the editor stays usable; #+RESULTS: shows it running, then
  ## the output. With :cache yes, an unchanged block is not run again.
  babelExecuteImpl(app, false)
proc babelExecuteForce*(app: var App) =
  ## Run the src block at the cursor even if :cache yes says its results
  ## are current.
  babelExecuteImpl(app, true)

proc queueBlockAt(app: var App; idx: int; force: bool) =
  ## Queue block `idx` (re-located: earlier placeholders shift lines).
  let blocks = blockTable(app)
  if idx < 0 or idx >= blocks.len: return
  app.ed.gotoLine(blocks[idx].header + 2, 0)   # 1-based: the first body line
  babelExecuteImpl(app, force)

proc queuedReply(app: App): string = "queued: jobs " & app.lastJobIds.mapIt($it).join(" ")

proc babelExecuteDeps*(app: var App): string {.discardable.} =
  ## Run the block at the cursor after its transitive dependencies (`:depends`,
  ## `:var`), dependencies first; dependencies already fresh in the session are
  ## skipped (make-style). Returns the ctl reply.
  let cur = app.ed.currentLine
  let blocks = blockTable(app)
  let target = blockAtLine(blocks, cur)
  if target < 0:
    app.msg = "not in a src block"; return "error: not in a src block"
  var problems: seq[string]
  let order = dependencyOrder(blocks, target, problems)
  if problems.len > 0:
    app.msg = "deps: " & problems[0]; return "error: " & problems.join("; ")
  app.lastJobIds.setLen(0)
  var skipped = 0
  for idx in order:
    let bs = blockTable(app)
    if idx != target and isFresh(app, bs[idx]): inc skipped; continue
    queueBlockAt(app, idx, false)
  let bs = blockTable(app)
  app.ed.gotoLine(bs[target].header + 2, 0)
  app.msg = "deps: queued " & $app.lastJobIds.len & " job(s); " & $skipped &
            " dependenc" & (if skipped == 1: "y" else: "ies") & " already up to date"
  queuedReply(app)

proc babelExecuteDepsCmd(app: var App) = discard babelExecuteDeps(app)

proc runStale*(app: var App): string {.discardable.} =
  ## Queue every block that is not fresh -- its code or a dependency changed
  ## since its results were made, or it has not run in the live session (e.g.
  ## after a restart) -- top to bottom. Cached R blocks restore from disk.
  let cur = app.ed.currentLine
  app.lastJobIds.setLen(0)
  let n = blockTable(app).len
  var stale = 0
  for idx in 0 ..< n:
    let bs = blockTable(app)
    if idx >= bs.len: break
    if not (gRepls.hasKey(bs[idx].lang) or isCommandLang(bs[idx].lang)) or
       isFresh(app, bs[idx]): continue
    inc stale
    queueBlockAt(app, idx, false)
  app.ed.gotoLine(min(cur, app.ed.getLineCount() - 1) + 1, 0)
  app.msg = "run-stale: " & $stale & " of " & $n & " blocks stale, " &
            $app.lastJobIds.len & " job(s) queued"
  queuedReply(app)

proc runStaleCmd(app: var App) = discard runStale(app)

proc inferBlockDeps*(app: var App): string {.discardable.} =
  ## Infer each R block's dependencies from what it reads and what earlier
  ## blocks (same session) assign, then rewrite the `:depends` header args --
  ## naming the blocks that are depended on (`#+name:`) where needed. The change
  ## is shown in the diff pane; undo by editing (or reverting) as usual.
  let blocks = blockTable(app)
  var rIdx: seq[int]
  var bodies: seq[string]
  for b in blocks:
    if b.lang == "r":
      rIdx.add b.idx; bodies.add b.body
  if rIdx.len == 0:
    app.msg = "infer-block-deps: no R blocks"; return app.msg
  var err = ""
  let found = rSymbols(bodies, err)
  if err.len > 0:
    app.msg = "infer-block-deps: " & err; return app.msg
  var syms = newSeq[SymInfo](blocks.len)
  for k, i in rIdx: syms[i] = found[k]
  let inferred = inferDepends(blocks, syms, ["r"])
  var names = newSeq[string](blocks.len)
  var taken: HashSet[string]
  for b in blocks:
    names[b.idx] = b.name
    if b.name.len > 0: taken.incl b.name
  for deps in inferred:
    for j in deps:
      if names[j].len == 0:
        names[j] = suggestName(blocks[j], syms[j], taken)
        taken.incl names[j]
  var lines: seq[string]
  for i in 0 ..< app.ed.getLineCount(): lines.add app.ed.getLineText(i)
  let old = lines.join("\n")
  var headers, named = 0
  for i in countdown(blocks.high, 0):           # bottom-up: insertions keep indices valid
    let b = blocks[i]
    if b.lang != "r" or not syms[i].ok: continue
    let ln = lines[b.header]
    let indent = ln[0 ..< ln.len - ln.strip(trailing = false).len]
    let toks = strutils.splitWhitespace(ln)
    var keep: seq[string]
    var k = 0
    while k < toks.len:
      if toks[k] == ":depends":
        inc k
        while k < toks.len and not toks[k].startsWith(":"): inc k
      else:
        keep.add toks[k]; inc k
    if inferred[i].len > 0:
      keep.add ":depends"
      for j in inferred[i]: keep.add refName(names[j])
    let newLn = indent & keep.join(" ")
    if newLn != ln:
      lines[b.header] = newLn; inc headers
    if b.name.len == 0 and names[i].len > 0:
      lines.insert(indent & "#+name: " & names[i], b.header); inc named
  let newText = lines.join("\n")
  if newText == old:
    app.msg = "infer-block-deps: headers already match (" & $rIdx.len & " R blocks)"
    return app.msg
  let curLine = app.ed.currentLine
  app.ed.setText(newText)
  app.ed.markChanged()
  app.ed.gotoLine(min(curLine, app.ed.getLineCount() - 1) + 1, 0)
  showDiff(app, old, newText, "infer-block-deps", app.filePath)
  app.msg = "infer-block-deps: " & $headers & " header(s) updated, " & $named &
            " block(s) named (" & $rIdx.len & " R blocks)"
  app.msg

proc inferBlockDepsCmd(app: var App) = discard inferBlockDeps(app)

proc srcBlockHeaderLines(app: App): seq[int] =
  ## 0-based line indices of every `#+begin_src` / ```{r} header in the buffer.
  let total = app.ed.getLineCount()
  for i in 0 ..< total:
    let low = strutils.strip(app.ed.getLineText(i)).toLowerAscii
    if low.startsWith("#+begin_src") or low.startsWith("```{r"):
      result.add i

proc babelExecuteBuffer*(app: var App): string {.discardable.} =
  ## Queue every src block in the buffer, top to bottom, each in its own
  ## `:session` -- the buffer-wide `C-c C-c`. Blocks are re-scanned each
  ## iteration because each block's `#+RESULTS` placeholder shifts the lines
  ## below it. Runs in the same session execute in buffer order (the session
  ## queue is FIFO); different sessions run in parallel. Returns
  ## "queued: jobs <id> <id> ..." (the ctl `run-all` reply: the client waits on
  ## those ids and reports errors per block).
  let n = srcBlockHeaderLines(app).len
  var ids: seq[string]
  for idx in 0 ..< n:
    let headers = srcBlockHeaderLines(app)   # re-scan: placeholders shifted lines
    if idx >= headers.len: break
    app.ed.gotoLine(min(headers[idx] + 2, app.ed.getLineCount()), 0)  # a body line
    app.lastJobIds.setLen(0)
    babelExecute(app)
    for id in app.lastJobIds: ids.add $id
  app.msg = "run-all: queued " & $ids.len & " of " & $n & " blocks"
  "queued: jobs " & ids.join(" ")

proc babelExecuteBufferCmd*(app: var App) =
  ## Run every src block in the buffer, top to bottom, each in its session.
  ## Blocks of one session run in order; different sessions in parallel.
  discard babelExecuteBuffer(app)

# -- control-socket verbs ------------------------------------------------------

proc ctlRunBlock(app: var App; args: seq[string]; body: string): string =
  let parts = @["run-block"] & args   # as the built-in verb had them
  # run the src block at/containing 1-based <line> or named
  # Position + run in ONE request (so the cursor is right when babel runs), the
  # editor's own C-c C-c: executes in the block's :session and writes #+RESULTS.
  # parts[1] is a 1-based line number OR a #+name: — names survive the line
  # shifts that result insertions cause, so agents don't re-list blocks
  # before every run (roadmap item, 2026-10-20).
  var ln = -1
  if parts.len > 1 and parts[1].len > 0:
    try: ln = parseInt(parts[1]) - 1
    except ValueError:
      let want = parts[1]
      let total = app.ed.getLineCount()
      var i = 0
      while i < total and ln < 0:
        let t = strutils.strip(app.ed.getLineText(i))
        if t.toLowerAscii.startsWith("#+name:") and
           strutils.strip(t[7 .. ^1]) == want:
          var j = i + 1
          while j < min(i + 4, total):
            let l2 = strutils.strip(app.ed.getLineText(j)).toLowerAscii
            if l2.startsWith("#+begin_src") or l2.startsWith("```"):
              ln = j; break
            inc j
        inc i
      if ln < 0: return "error: no src block named '" & want & "'"
  else:
    ln = app.ed.currentLine
  ln = clamp(ln, 0, app.ed.getLineCount() - 1)
  # `blocks` reports the header line; babel wants a body line.
  let low = strutils.strip(app.ed.getLineText(ln)).toLowerAscii
  if low.startsWith("#+begin_src") or low.startsWith("```"):
    ln = min(ln + 1, app.ed.getLineCount() - 1)
  app.ed.gotoLine(ln + 1, 0)           # `ln` is 0-based; gotoLine is 1-based
  let flags = if parts.len > 2: parts[2] else: ""
  app.lastJobIds.setLen(0)
  if "--deps" in flags:                # the block after its stale dependencies
    result = babelExecuteDeps(app)
    if result.startsWith("queued") and app.lastJobIds.len == 0:
      result = "error: " & app.msg     # e.g. a :cache hit with nothing to do
  else:
    if "--force" in flags: babelExecuteForce(app) else: babelExecute(app)
    # Queued, not run: reply with the job id(s) at once (the client waits on them).
    result = if app.lastJobIds.len > 0: "queued: jobs " & app.lastJobIds.mapIt($it).join(" ")
             else: "ok: " & app.msg      # nothing to run (cache hit) or an error

proc ctlRunAll(app: var App; args: seq[string]; body: string): string =
  # queue EVERY src block; reply with the job ids
  result = babelExecuteBuffer(app)

proc ctlRunStale(app: var App; args: seq[string]; body: string): string =
  # queue the stale blocks only (make-style)
  result = runStale(app)
  if app.lastJobIds.len == 0: result = "ok: " & app.msg

proc ctlInferDeps(app: var App; args: seq[string]; body: string): string =
  # infer R :depends headers from the code
  result = "ok: " & inferBlockDeps(app)

proc ctlBlocks(app: var App; args: seq[string]; body: string): string =
  let total = app.ed.getLineCount()
  var i = 0
  while i < total:
    let ln = strutils.strip(app.ed.getLineText(i))
    let low = ln.toLowerAscii
    if low.startsWith("#+begin_src") or low.startsWith("```{r"):
      result.add $(i + 1) & ": " & ln & "\n"
    inc i
  if result.len == 0: result = "(no src blocks)"

# -- the package ----------------------------------------------------------------

proc extend*(app: var App) =
  defcommand("babel-execute", "Org-babel: run this src block", babelExecute)
  defcommand("babel-execute-force", "Org-babel: run this src block, ignoring :cache", babelExecuteForce)
  defcommand("babel-execute-deps", "Org-babel: run this block after its (stale) dependencies", babelExecuteDepsCmd)
  defcommand("run-stale", "Org-babel: run every stale block (code/deps changed, or not run in this session)", runStaleCmd)
  defcommand("infer-block-deps", "Org-babel: infer R block dependencies, update :depends / #+name headers", inferBlockDepsCmd)
  defcommand("run-all", "Org-babel: run every src block in the buffer, top to bottom", babelExecuteBufferCmd)
  bindkey("C-c C-c", "babel-execute")   # run the org src block
  bindkey("C-c C-b", "run-all")         # run EVERY src block, top to bottom
  registerCtlVerb("run-block", "run-block [line|name] [--deps] [--force]: run a src block " &
    "in its session, writing #+RESULTS (replies with the job ids)", ctlRunBlock)
  registerCtlVerb("run-all", "run-all: queue every src block, top to bottom", ctlRunAll)
  registerCtlVerb("run-stale", "run-stale: queue the stale blocks (code or dependencies " &
    "changed, or not run in this session)", ctlRunStale)
  registerCtlVerb("infer-deps", "infer-deps: infer R :depends headers from the code", ctlInferDeps)
  registerCtlVerb("blocks", "blocks: the buffer's src blocks, one per line as <line>: <header>",
    ctlBlocks)
