## How a src block runs: its session, where (a remote host or here), whether
## it draws a figure and with which device, and how its results are written --
## read from its header the way wkbenchless's babel reads it, and the code
## that is actually sent to the interpreter (an R figure block wrapped in its
## graphics device). Pure functions over the document's lines.

import std/[os, strutils, tables]
import ./blocks

type
  RunSettings* = object
    lang*: string              ## lower case ("r", "python", "julia", "bash", ...)
    session*: string           ## `:session` name, "default" when none
    host*, dir*, meth*: string ## `:ssh` / TRAMP `:dir`: a remote run ("" host: here)
    fileOut*: string           ## `:file`: the block draws this figure
    width*, height*, units*, devType*: string   ## figure device args, as written
    res*: int
    rawResults*: bool          ## `:results raw` / `org`: output spliced verbatim
    drawerResults*: bool       ## `:results drawer`: verbatim inside :RESULTS:/:END:
    eval*: string              ## `:eval` value ("" none; "no"/"never" = never run)

type
  BlockCommand* = proc (code: string; st: RunSettings; docDir: string): string {.closure.}
    ## Turns a block's code into a bash script that does the work (a renderer
    ## run on the block's text, say); its output is the block's output, and a
    ## line starting "Error" marks a failed run. `docDir` is the org file's
    ## folder, which relative paths (`:file`, `:dir`) are relative to.

var gBlockCommands*: Table[string, BlockCommand]
  ## Languages that have no interpreter of their own: a block in one runs as a
  ## bash job (its session's bash), so C-c C-c, run-all, staleness, `:cache`
  ## and `:file` links work for it as for any block.

proc registerBlockCommand*(lang: string; toShell: BlockCommand) =
  ## Run `lang` blocks through `toShell` in bash -- e.g. wkb-mermaid's
  ## `mermaid` blocks, drawn by the nimaid tool into their `:file`.
  gBlockCommands[lang.toLowerAscii] = toShell

proc isCommandLang*(lang: string): bool = gBlockCommands.hasKey(lang.toLowerAscii)

proc parseSshDir*(v: string): tuple[host, path, meth: string] =
  ## TRAMP-style `/method:user@host:/path` -> (user@host, /path, method); a plain
  ## path -> ("", path, ""). Surrounding quotes are dropped (org allows `:dir "..."`).
  ## Multi-hop `/ssh:hop|method:user@host:/path` uses the last hop's host --
  ## `meth` is that hop's method ("" for ssh-like ones).
  let v = if v.len >= 2 and v[0] == '"' and v[^1] == '"': v[1 .. ^2] else: v
  let c0 = v.find(':')
  if not v.startsWith("/") or c0 < 0 or '/' in v[1 ..< c0]: return ("", v, "")
  let hop = v[1 .. ^1].split('|')[^1]        # "method:user@host:/path"
  let m = hop.find(':')
  if m < 0: return ("", v, "")
  let meth = hop[0 ..< m]
  let d = hop[m + 1 .. ^1]
  let c = d.find(':')
  let (host, path) = if c >= 0: (d[0 ..< c], d[c + 1 .. ^1]) else: (d, "")
  (host, path, if meth in ["ssh", "sshx", "scp", "scpx", "rsync"]: "" else: meth)

proc isNumber(s: string): bool =
  try: (discard parseFloat(s); true) except ValueError: false

proc applyArgs(s: var RunSettings; toks: openArray[string]) =
  ## Fill only unset fields: the first token list given wins (the block's own
  ## header, then its #+header: lines, then the document's defaults).
  var k = 0
  while k < toks.len:
    let t = toks[k]
    let next = if k + 1 < toks.len: toks[k + 1] else: ""
    if t == ":session" and next.len > 0 and s.session.len == 0:
      s.session = next
    elif t == ":ssh" and next.len > 0 and s.host.len == 0:
      s.host = next
    elif t == ":dir" and next.len > 0 and s.dir.len == 0 and s.host.len == 0:
      let (h, p, m) = parseSshDir(next)
      if h.len > 0:
        s.host = h
        s.meth = m
      s.dir = p
    elif t == ":file" and next.len > 0 and s.fileOut.len == 0:
      s.fileOut = next
    elif t == ":width" and next.len > 0 and s.width.len == 0:
      if next.isNumber: s.width = next
    elif t == ":height" and next.len > 0 and s.height.len == 0:
      if next.isNumber: s.height = next
    elif t == ":units" and next.len > 0 and s.units.len == 0:
      s.units = next
    elif t == ":res" and next.len > 0 and s.res == 0:
      s.res = (try: parseInt(next) except ValueError: 0)
    elif t == ":type" and next.len > 0 and s.devType.len == 0:
      s.devType = next
    elif t == ":eval" and next.len > 0 and s.eval.len == 0:
      s.eval = next.toLowerAscii
    elif t == ":results":
      # `:results output raw` (or `org`) means org splices the output verbatim
      # instead of `: `-prefixing it, so emitted org tables render as tables.
      var j = k + 1
      while j < toks.len and not toks[j].startsWith(":"):
        if toks[j] == "raw" or toks[j] == "org": s.rawResults = true
        if toks[j] == "drawer":
          s.rawResults = true
          s.drawerResults = true
        inc j
    inc k

proc blockSettings*(lines: openArray[string]; header: int; isRmd = false): RunSettings =
  ## The settings of the block whose `#+begin_src` (or Rmd ```{r) is `header`.
  let hdr = lines[header].strip().splitWhitespace()
  result.lang = if isRmd: "r" elif hdr.len >= 2: hdr[1].toLowerAscii else: ""
  var headerLineArgs: seq[string]
  if not isRmd:
    # #+header: lines directly above the block carry args too -- org puts
    # :width/:height/:res/:type there by convention (nearest line first)
    var h = header - 1
    while h >= 0:
      let hl = lines[h].strip()
      if hl.toLowerAscii.startsWith("#+header:"):
        for t in hl.splitWhitespace()[1 .. ^1]: headerLineArgs.add t
        dec h
      else: break
  result.applyArgs(if hdr.len > 2: hdr[2 .. ^1] else: @[])   # the block header first
  result.applyArgs(headerLineArgs)                          # then #+header: lines
  result.applyArgs(propertyHeaderArgs(lines, result.lang))  # then document defaults
  if result.session.len == 0: result.session = "default"

proc remote*(s: RunSettings): bool = s.host.len > 0
proc never*(s: RunSettings): bool = s.eval in ["no", "never"]

proc figureDevice*(s: RunSettings): string =
  ## The R graphics device a `:file` block draws on, by the file's extension.
  case s.fileOut.splitFile.ext.toLowerAscii
  of ".png": "png"
  of ".pdf": "pdf"
  of ".svg": "svg"
  of ".jpeg", ".jpg": "jpeg"
  of ".bmp": "bmp"
  of ".tiff", ".tif": "tiff"
  else: "png"

proc runCode*(s: RunSettings; body: string): string =
  ## The code sent for a block: its (dedented) body, an R `:file` block wrapped
  ## so the figure is saved where the link will point.
  result = body
  if s.fileOut.len > 0:
    let dev = s.figureDevice
    var devArgs = "\"" & s.fileOut & "\""
    if s.width.len > 0: devArgs.add ", width=" & s.width
    if s.height.len > 0: devArgs.add ", height=" & s.height
    # Bitmap devices take `units` (default px: ":width 9 :units in" without it
    # made a 9-PIXEL-wide image); pdf/svg are always inches and reject it.
    if s.units.len > 0 and dev notin ["pdf", "svg"]: devArgs.add ", units=\"" & s.units & "\""
    if s.res > 0: devArgs.add ", res=" & $s.res
    if s.devType.len > 0: devArgs.add ", type=\"" & s.devType & "\""
    result = (if s.lang == "r": "dir.create(dirname(\"" & s.fileOut &
                "\"), recursive=TRUE, showWarnings=FALSE)\n" else: "") &
             dev & "(" & devArgs & ")\n" & body & "\ntry(dev.off(), silent=TRUE)\n"
