## Babel blocks run asynchronously: a block gets a placeholder that its
## finished run replaces, run-all queues every block, a placeholder left by
## an earlier editor is replaced, and #+PROPERTY sessions apply. Built by the
## editor's tester with the editor's settings (src/tester.nim).

import std/[strutils, times, tables]
from std/os import findExe
from std/os as stdos import nil
template sleep(ms: int) = stdos.sleep(ms)
import wkbcore
import orgbabel

# -- babel level: placeholder, then results --------------------------------------
registerBuiltins()
var app: App
extend(app)
app.ed.lang = langOrg
app.ed.setText("""* Notebook

#+begin_src bash :session t
sleep 1; echo one
#+end_src

#+begin_src bash :session t
echo two
#+end_src
""")
app.ed.gotoLine(4, 0)                      # body of block 1 (1-based)
babelExecute(app)
doAssert app.lastJobIds.len == 1
let job1 = app.lastJobIds[0]
doAssert (runningPrefix & $job1 & "]") in app.ed.fullText(), app.ed.fullText()

# re-running a block that is still running is refused (its placeholder stays)
app.lastJobIds.setLen(0)
app.ed.gotoLine(4, 0)
babelExecute(app)
doAssert app.lastJobIds.len == 0 and "already running" in app.msg, app.msg

let t2 = epochTime()
while runningJobsLabel(app).len > 0 and epochTime() - t2 < 20:
  discard pollJobs(app)
  sleep(10)
let txt = app.ed.fullText()
doAssert runningPrefix notin txt, txt
doAssert "]:\n: one" in txt, txt                 # #+RESULTS[<hash>]:
echo "babel placeholder -> results ok"

# run-all queues every block; same session runs them in buffer order
let reply = babelExecuteBuffer(app)
doAssert reply.startsWith("queued: jobs "), reply
let t3 = epochTime()
while runningJobsLabel(app).len > 0 and epochTime() - t3 < 20:
  discard pollJobs(app)
  sleep(10)
let txt2 = app.ed.fullText()
doAssert "]:\n: one" in txt2 and "]:\n: two" in txt2, txt2
doAssert txt2.count("#+RESULTS[") == 2, txt2
echo "run-all ok: ", reply

# a placeholder no live job owns (a stopped run, or saved by an earlier editor)
# does not block the block: it runs and its results replace the placeholder
app.ed.setText("""* Notebook

#+begin_src bash :session t
echo three
#+end_src

#+RESULTS:
""" & runningPrefix & "999]\n")
app.ed.gotoLine(4, 0)
app.lastJobIds.setLen(0)
babelExecute(app)
doAssert app.lastJobIds.len == 1, app.msg
let t4 = epochTime()
while runningJobsLabel(app).len > 0 and epochTime() - t4 < 20:
  discard pollJobs(app)
  sleep(10)
let txt3 = app.ed.fullText()
doAssert runningPrefix notin txt3 and "]:\n: three" in txt3, txt3
echo "stale placeholder ok"

# Ctrl+Enter in a block without :session uses the #+PROPERTY header-args
# session (both "header-args:bash" and the "header-args bash" spacing)
for prop in ["#+PROPERTY: header-args:bash :session hs1",
             "#+PROPERTY: header-args bash :session hs2 :results output"]:
  let toks = strutils.splitWhitespace(prop)
  let want = "bash/" & toks[toks.find(":session") + 1]
  app.ed.setText(prop & "\n\n#+begin_src bash\necho x\n#+end_src\n")
  app.ed.gotoLine(4, 0)
  runLine(app)
  doAssert app.sessions.hasKey(want), prop & " -> " & app.msg
echo "property session ok"
echo "ALL OK"
