## nimteractive blocks through C-c C-c: the warm Nim session (the editor's
## `nim-host`) runs `#+begin_src nimteractive` blocks, state carrying from one
## to the next, results written below each. Needs a built editor: WKB_EDITOR
## names it (skipped without). Built by the editor's tester (src/tester.nim).

import std/[os, sequtils, strutils, tables, times]
import wkbcore
import orgbabel

let editor = getEnv("WKB_EDITOR")
if editor.len == 0 or not fileExists(editor):
  echo "WKB_EDITOR not set: skipped (needs a built wkbenchless for nim-host)"
  echo "ALL OK"
  quit(0)

registerBuiltins()
var app: App
extend(app)
registerRepl("nimteractive", ReplSpec(argv: @[editor, "nim-host"], cwd: getTempDir(),
                                      prime: "", ready: "", run: "RUN {file} {nonce}\n",
                                      quit: "QUIT\n"))
app.ed.lang = langOrg
app.termActive = -1
app.ed.setText("""* Nim

#+begin_src nimteractive
let x = 21
echo "x*2 = ", x * 2
#+end_src

#+begin_src nimteractive
echo "again: ", x + 1
#+end_src
""")

proc settle(app: var App; limit = 120.0) =
  let t0 = epochTime()
  while runningJobsLabel(app).len > 0 and epochTime() - t0 < limit:
    discard pollJobs(app)
    os.sleep(20)
  doAssert runningJobsLabel(app).len == 0, "jobs did not finish: " & jobsSummary(app)

app.ed.gotoLine(4, 0)
babelExecute(app)
settle(app)
for i in 0 ..< app.ed.getLineCount():   # the second block's body (results moved it)
  if app.ed.getLineText(i).startsWith("echo \"again"): app.ed.gotoLine(i + 1, 0)
babelExecute(app)
settle(app)
let txt = app.ed.fullText()
doAssert ": x*2 = 42" in txt, txt
doAssert ": again: 22" in txt, txt
doAssert runningPrefix notin txt, txt
echo "nimteractive blocks ok"

# -- :cache yes: the block's values kept by the session ---------------------------
let runs = getTempDir() / "wkb-test-nimt-cache-runs.txt"
removeFile(runs)
for d in walkDirs(getCacheDir() / "wkbenchless" / "nim-sessions" / "*" / "blocks"): removeDir(d)
app.ed.setText("""* Cached

#+begin_src nimteractive :cache yes
import std/os
let fit = block:
  writeFile(""" & "\"" & runs & "\"" & """, "x" & (if fileExists(""" & "\"" & runs & "\"" & """): readFile(""" & "\"" & runs & "\"" & """) else: ""))
  @[0.41, 0.23]
echo "fitted ", fit.len
#+end_src

#+begin_src nimteractive
echo "h2 = ", fit[0]
#+end_src
""")
proc gotoBody(app: var App; prefix: string) =
  for i in 0 ..< app.ed.getLineCount():
    if app.ed.getLineText(i).startsWith(prefix): app.ed.gotoLine(i + 1, 0); return
proc runCount(): int = (if fileExists(runs): readFile(runs).len else: 0)

app.gotoBody("let fit")
babelExecute(app)
settle(app)
doAssert ": fitted 2" in app.ed.fullText() and runCount() == 1, app.ed.fullText()
app.gotoBody("let fit")
babelExecute(app)
settle(app)
doAssert "cache hit" in app.msg and runCount() == 1, app.msg
echo "cached block runs once, then a cache hit ok"

discard interruptJob(app, 0)
for key in toSeq(app.sessions.keys):            # the session restarts (as after a crash)
  if key.startsWith("nimteractive/"):
    app.sessions[key].closeSession()
    app.sessions.del key
app.ranIn.clear()
let before = app.ed.fullText()
app.gotoBody("let fit")
babelExecute(app)
settle(app)
doAssert app.ed.fullText() == before, "a cache load leaves the results as they are"
doAssert runCount() == 1, "loaded, not recomputed: " & $runCount()
app.gotoBody("let fit")                     # forced: runs again, results rewritten
babelExecuteForce(app)
settle(app)
doAssert ": fitted 2" in app.ed.fullText() and runCount() == 2, $runCount()
app.gotoBody("echo \"h2")
babelExecute(app)
settle(app)
doAssert ": h2 = 0.41" in app.ed.fullText(), app.ed.fullText()
echo "after a restart the values load, the next block sees them ok"
echo "ALL OK"
