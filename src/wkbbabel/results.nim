## A block's results: the printout a run produced, cleaned as a terminal
## would show it, written below the block as `#+RESULTS:` (wkbenchless), and
## read back from a document as the printout that made it (Cartouche checks a
## new run against it). `resultLines` and `storedResult` are inverses for what
## wkbenchless writes; org-babel's own forms (example blocks, tables) are read
## too, so a notebook run in Emacs can be checked as well.

import std/strutils

type
  ResultKind* = enum
    rkNone      ## no #+RESULTS below the block
    rkText      ## `: `-prefixed lines (or an example block): the printout
    rkRaw       ## `:results raw`/`org`: the printout spliced in as is
    rkDrawer    ## `:results drawer`: verbatim between :RESULTS: and :END:
    rkTable     ## an org table (babel's value results)
    rkFile      ## `[[file:...]]`: a figure the block drew
  StoredResult* = object
    kind*: ResultKind
    text*: string        ## the printout (the file's path for rkFile)
    line*: int           ## 0-based line of `#+RESULTS`, -1 if none

proc stripAnsi*(s: string): string =
  ## Remove CSI (ESC[ ... final) and OSC (ESC] ... BEL) sequences and CRs.
  var i = 0
  while i < s.len:
    let c = s[i]
    if c == '\e' and i + 1 < s.len and s[i+1] == '[':
      i += 2
      while i < s.len and s[i] notin {'@'..'~'}: inc i
      if i < s.len: inc i
    elif c == '\e' and i + 1 < s.len and s[i+1] == ']':
      i += 2
      while i < s.len and s[i] notin {'\a', '\e'}: inc i
      if i < s.len and s[i] == '\a': inc i
    elif c == '\e':
      i += 2
    elif c == '\n' or c == '\t':
      result.add c; inc i
    elif c < ' ':
      inc i
    else:
      result.add c; inc i

proc overstrikeCR*(s: string): string =
  ## What a terminal would leave on screen: progress meters (OpenMx's optimizer
  ## lines, say) redraw one line with bare "\r"; keep only what follows the
  ## last one on each line instead of every overwritten frame. A "\r\n" line
  ## end is not a redraw.
  var lines: seq[string]
  for raw in s.split('\n'):
    var ln = raw
    if ln.len > 0 and ln[^1] == '\r': ln.setLen(ln.len - 1)
    let cr = ln.rfind('\r')
    lines.add(if cr >= 0: ln[cr + 1 .. ^1] else: ln)
  lines.join("\n")

proc cleanOutput*(outp: string): string =
  ## A run's printout as it is written to #+RESULTS: no colours, no redrawn frames.
  stripAnsi(overstrikeCR(outp))

proc resultLines*(outp, fileOut: string; rawResults: bool; drawer = false): seq[string] =
  ## The body of a `#+RESULTS:` element for this output.
  if fileOut.len == 0 and drawer:
    # org's `:results drawer`: verbatim (tables render) inside a drawer, which
    # also keeps blank lines from ending the element.
    var lines = outp.split('\n')
    while lines.len > 0 and strutils.strip(lines[0]).len == 0: lines.delete(0)
    while lines.len > 0 and strutils.strip(lines[^1]).len == 0: lines.setLen(lines.len - 1)
    result = @[":RESULTS:"] & lines & @[":END:"]
    return
  if fileOut.len > 0:
    result.add "[[file:" & fileOut & "]]"
  elif strutils.strip(outp).len == 0:
    if not rawResults: result.add ": "
  elif rawResults:
    for ln in outp.split('\n'): result.add ln          # verbatim: org tables render as tables
  else:
    for ln in outp.split('\n'): result.add ": " & ln

proc endsElement(ln: string): bool =
  ## A line that ends a raw results element: blank, a heading, a keyword line.
  let t = ln.strip()
  var stars = 0
  while stars < ln.len and ln[stars] == '*': inc stars
  let heading = stars > 0 and stars < ln.len and ln[stars] == ' '
  t.len == 0 or heading or t.toLowerAscii.startsWith("#+")

proc storedResult*(lines: openArray[string]; resultsLine: int): StoredResult =
  ## The results element at `resultsLine` (a `#+RESULTS` line), as the printout
  ## that produced it. -1 gives rkNone.
  result.line = resultsLine
  if resultsLine < 0 or resultsLine >= lines.len: return StoredResult(kind: rkNone, line: -1)
  var i = resultsLine + 1
  if i >= lines.len:
    return StoredResult(kind: rkText, line: resultsLine)
  let first = lines[i].strip()
  let low = first.toLowerAscii
  var body: seq[string]
  if first.toUpperAscii == ":RESULTS:":
    result.kind = rkDrawer
    inc i
    while i < lines.len and lines[i].strip().toUpperAscii != ":END:":
      body.add lines[i]
      inc i
  elif first.startsWith("[[file:") and first.endsWith("]]"):
    return StoredResult(kind: rkFile, text: first[7 ..< first.len - 2], line: resultsLine)
  elif low.startsWith("#+begin_example") or low.startsWith("#+begin_src"):
    result.kind = rkText
    let endTag = if low.startsWith("#+begin_example"): "#+end_example" else: "#+end_src"
    inc i
    while i < lines.len and not lines[i].strip().toLowerAscii.startsWith(endTag):
      body.add lines[i]
      inc i
  elif first.startsWith(":") and (first.len == 1 or first[1] == ' '):
    result.kind = rkText
    while i < lines.len:
      let t = lines[i].strip(trailing = false)
      if t == ":": body.add ""
      elif t.startsWith(": "): body.add t[2 .. ^1]
      else: break
      inc i
  elif first.startsWith("|"):
    result.kind = rkTable
    while i < lines.len and lines[i].strip().startsWith("|"):
      body.add lines[i].strip()
      inc i
  else:
    result.kind = rkRaw
    while i < lines.len and not endsElement(lines[i]):
      body.add lines[i]
      inc i
  while body.len > 0 and body[^1].strip().len == 0: body.setLen(body.len - 1)
  result.text = body.join("\n")
