## Org src blocks as a dependency graph -- pure functions over a document's
## lines, shared by wkbenchless (the editor) and Cartouche (Reproduce).
##
## A block names itself with `#+name:` (org's affiliated keyword) and lists what
## it needs with `:depends a b ...` (our header arg; Emacs ignores unknown ones)
## or org's own `:var x=otherblock`. Each block gets a content hash over its
## language, session, header args, body AND the hashes of its dependencies, so
## editing a block makes everything downstream stale -- make-style. The hash is
## stored org-style in `#+RESULTS[<hash>]:`; a stored hash that differs from the
## block's current one means its results are older than its code.

import std/[strutils, tables]
import checksums/md5          # std/md5 is deprecated (moves out of stdlib)

type
  BlockInfo* = object
    idx*: int                  ## ordinal among the buffer's src blocks
    header*: int               ## 0-based line of `#+begin_src`
    endLine*: int              ## 0-based line of `#+end_src`
    nameLine*: int             ## 0-based line of `#+name:`, -1 if unnamed
    lang*, name*, session*: string
    args*: seq[string]         ## header tokens: `#+header:` lines, then the begin_src line
    depends*: seq[string]      ## `:depends` names + `:var` block references
    cache*: bool               ## `:cache yes`
    body*: string
    resultsLine*: int          ## 0-based `#+RESULTS` line, -1 if none
    storedHash*: string        ## the hash in `#+RESULTS[<hash>]:`, "" if none
    hash*: string              ## current content hash (see computeHashes)

const affiliated = ["#+name:", "#+caption:", "#+header:", "#+attr_", "#+label:"]

proc isAffiliated(low: string): bool =
  for a in affiliated:
    if low.startsWith(a): return true

proc argValues*(toks: seq[string]; key: string): seq[string] =
  ## Every value token following each occurrence of `key` (up to the next `:arg`).
  var k = 0
  while k < toks.len:
    if toks[k] == key:
      var j = k + 1
      while j < toks.len and not toks[j].startsWith(":"):
        result.add toks[j]
        inc j
      k = j
    else: inc k

proc varRefs(vals: seq[string]): seq[string] =
  ## `:var x=block`, `x=block()`, `x=block[2:3]` -> "block"; literals are skipped.
  for v in vals:
    for part in v.split(','):
      let eq = part.find('=')
      if eq < 0: continue
      var rhs = part[eq + 1 .. ^1].strip()
      for stop in ['(', '[']:
        let p = rhs.find(stop)
        if p >= 0: rhs = rhs[0 ..< p]
      if rhs.len == 0 or rhs[0] in {'"', '\'', '0'..'9', '-'}: continue
      result.add rhs

proc parseResultsHash(line: string): string =
  ## "#+RESULTS[abc123]:" -> "abc123" ("" for a plain "#+RESULTS:").
  let s = line.strip()
  let a = s.find('[')
  let b = s.find(']')
  if s.toLowerAscii.startsWith("#+results[") and a >= 0 and b > a: s[a + 1 ..< b] else: ""

proc parseBlocks*(lines: seq[string]; defaults = initTable[string, seq[string]]()): seq[BlockInfo] =
  ## Every `#+begin_src` block, with names, args (document defaults for the
  ## block's language appended last, so the block's own args win), dependencies,
  ## body and stored results hash.
  var i = 0
  while i < lines.len:
    let low = lines[i].strip().toLowerAscii
    if not low.startsWith("#+begin_src"):
      inc i; continue
    var b = BlockInfo(idx: result.len, header: i, nameLine: -1, resultsLine: -1)
    let hdr = lines[i].strip().splitWhitespace()
    b.lang = if hdr.len >= 2: hdr[1].toLowerAscii else: ""
    var headerLineArgs: seq[string]
    var h = i - 1
    while h >= 0:
      let hl = lines[h].strip()
      let hlow = hl.toLowerAscii
      if not isAffiliated(hlow): break
      if hlow.startsWith("#+name:"):
        b.nameLine = h
        b.name = hl[hl.find(':') + 1 .. ^1].strip()
      elif hlow.startsWith("#+header:"):
        headerLineArgs.add hl.splitWhitespace()[1 .. ^1]
      dec h
    b.args = headerLineArgs & (if hdr.len > 2: hdr[2 .. ^1] else: @[])
    if defaults.hasKey(b.lang): b.args.add defaults[b.lang]
    let sess = argValues(b.args, ":session")
    b.session = if sess.len > 0: sess[0] else: "default"
    let cache = argValues(b.args, ":cache")
    b.cache = cache.len > 0 and cache[0].toLowerAscii == "yes"
    for d in argValues(b.args, ":depends"): b.depends.add d
    for d in varRefs(argValues(b.args, ":var")):
      if d notin b.depends: b.depends.add d
    var e = i + 1
    while e < lines.len and not lines[e].strip().toLowerAscii.startsWith("#+end_src"): inc e
    b.endLine = e
    var body: seq[string]
    for k in i + 1 ..< min(e, lines.len): body.add lines[k]
    b.body = body.join("\n")
    var p = e + 1
    while p < lines.len and lines[p].strip().len == 0: inc p
    if p < lines.len and lines[p].strip().toLowerAscii.startsWith("#+results"):
      b.resultsLine = p
      b.storedHash = parseResultsHash(lines[p])
    result.add b
    i = e + 1

proc refName*(name: string): string =
  ## How `:depends` refers to a block: header args are whitespace-separated, so a
  ## `#+name:` with spaces ("mx_ functions") is referenced with them as '_'.
  name.strip().splitWhitespace().join("_")

proc nameIndex*(blocks: seq[BlockInfo]): Table[string, int] =
  for b in blocks:
    if b.name.len > 0:
      if not result.hasKey(b.name): result[b.name] = b.idx
      let r = refName(b.name)
      if not result.hasKey(r): result[r] = b.idx

proc hashArgs(args: seq[string]): string =
  ## Header args that define the run (not `:cache`, which only says whether to
  ## skip it, nor `:depends`, which enters through the dependency hashes).
  var k = 0
  var keep: seq[string]
  while k < args.len:
    if args[k] in [":cache", ":depends"]:
      inc k
      while k < args.len and not args[k].startsWith(":"): inc k
    else:
      keep.add args[k]; inc k
  keep.join(" ")

proc hashVisit(blocks: var seq[BlockInfo]; names: Table[string, int];
               state: var seq[int]; i: int; problems: var seq[string]) =
  if state[i] == 2: return
  state[i] = 1
  var depHashes: seq[string]
  for d in blocks[i].depends:
    if not names.hasKey(d):
      problems.add "block " & $(i + 1) & ": unknown dependency '" & d & "'"
      continue
    let j = names[d]
    if state[j] == 1:
      problems.add "dependency cycle through '" & d & "'"
      continue
    hashVisit(blocks, names, state, j, problems)
    depHashes.add d & "=" & blocks[j].hash
  let b = blocks[i]
  blocks[i].hash = ($toMD5(b.lang & "\0" & b.session & "\0" & hashArgs(b.args) &
                           "\0" & b.body & "\0" & depHashes.join(",")))[0 ..< 12]
  state[i] = 2

proc computeHashes*(blocks: var seq[BlockInfo]): seq[string] =
  ## Fill `hash` for every block (dependencies first) and return problems:
  ## unknown dependency names and cycles. A block in a cycle hashes without the
  ## cyclic edge, so it still gets a stable hash.
  let names = nameIndex(blocks)
  var state = newSeq[int](blocks.len)   # 0 new, 1 visiting, 2 done
  for i in 0 ..< blocks.len: hashVisit(blocks, names, state, i, result)

proc orderVisit(blocks: seq[BlockInfo]; names: Table[string, int]; state: var seq[int];
                i: int; order, problems: var seq[string]; idxs: var seq[int]) =
  if state[i] == 2: return
  if state[i] == 1:
    problems.add "dependency cycle at block " & $(i + 1)
    return
  state[i] = 1
  for d in blocks[i].depends:
    if names.hasKey(d): orderVisit(blocks, names, state, names[d], order, problems, idxs)
    else: problems.add "block " & $(i + 1) & ": unknown dependency '" & d & "'"
  state[i] = 2
  idxs.add i

proc dependencyOrder*(blocks: seq[BlockInfo]; target: int; problems: var seq[string]): seq[int] =
  ## The transitive dependencies of `target`, dependencies first, target last.
  let names = nameIndex(blocks)
  var state = newSeq[int](blocks.len)
  var order: seq[string]
  orderVisit(blocks, names, state, target, order, problems, result)

# -- document defaults and code layout ---------------------------------------

const headerArgKeys* = ["session", "dir", "results", "exports", "tangle", "eval",
  "var", "cache", "noweb", "comments", "padline", "hlines", "colnames",
  "rownames", "wrap", "file", "output-dir", "mkdirp", "ssh"]

proc propertyHeaderArgs*(lines: openArray[string]; lang: string): seq[string] =
  ## Default header args for `lang` from `#+PROPERTY: header-args[:LANG| LANG] ...`
  ## lines (both "header-args:R" and the "header-args R" spacing are accepted;
  ## all-language props first, language-specific appended so they win).
  var allLang, langSpec: seq[string]
  for raw in lines:
    let ln = raw.strip()
    if not ln.toLowerAscii.startsWith("#+property:"): continue
    var rest = ln[ln.find(':') + 1 .. ^1].strip()
    if not rest.toLowerAscii.startsWith("header-args"): continue
    rest = rest["header-args".len .. ^1].strip()
    let toks = rest.splitWhitespace()
    if toks.len == 0: continue
    var propLang = ""
    var start = 0
    let key0 = toks[0].strip(chars = {':'}).toLowerAscii
    if not (toks[0].startsWith(":") and key0 in headerArgKeys):
      propLang = key0; start = 1                 # a language token (":R" or "R")
    if propLang.len == 0: allLang.add toks[start .. ^1]
    elif propLang == lang.toLowerAscii: langSpec.add toks[start .. ^1]
  allLang & langSpec

proc documentBlocks*(lines: seq[string]): seq[BlockInfo] =
  ## Every block of a document with its `#+PROPERTY` defaults applied (as babel
  ## does) and its current hash computed: what wkbenchless's block table holds.
  var defaults: Table[string, seq[string]]
  for ln in lines:
    let low = ln.strip().toLowerAscii
    if low.startsWith("#+begin_src"):
      let t = low.splitWhitespace()
      if t.len >= 2 and not defaults.hasKey(t[1]): defaults[t[1]] = propertyHeaderArgs(lines, t[1])
  result = parseBlocks(lines, defaults)
  discard computeHashes(result)

proc stale*(b: BlockInfo): bool =
  ## Its results were made by other code (it, its header or a dependency
  ## changed since), as far as the stored hash says; a block with results but
  ## no stored hash cannot tell and is not stale.
  b.resultsLine >= 0 and b.storedHash.len > 0 and b.storedHash != b.hash

proc dedentBody*(lines: openArray[string]): string =
  ## A block body without the indentation every line shares (org indents them).
  var minIndent = high(int)
  for ln in lines:
    if ln.strip().len == 0: continue
    var n = 0
    while n < ln.len and ln[n] in {' ', '\t'}: inc n
    minIndent = min(minIndent, n)
  if minIndent == high(int): minIndent = 0
  var outl: seq[string]
  for ln in lines:
    outl.add (if ln.len >= minIndent: ln[minIndent .. ^1] else: ln)
  outl.join("\n")
