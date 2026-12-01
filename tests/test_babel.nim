## nim c -r --path:../src tests/test_babel.nim   (needs checksums; R, python3,
## julia and bash are each used when installed, skipped when not)

import std/[os, osproc, strutils, unittest]
import wkbbabel

proc runBatch(lang: string; bodies: seq[string]): seq[string] =
  ## Run `bodies` as one session of `lang` the way Reproduce does (no sandbox).
  let dir = getTempDir() / "wkbbabel-test-" & lang
  removeDir(dir)
  createDir(dir)
  var files: seq[string]
  for k, b in bodies:
    let f = "block_" & $k & scriptExt(lang)
    writeFile(dir / f, b)
    files.add f
  let (ok, d) = driverFor(lang)
  doAssert ok
  let prog = "driver" & scriptExt(lang)
  writeFile(dir / prog, batchProgram(d, files))
  let cmd = case lang
    of "r": "Rscript --vanilla " & prog
    of "python": "python3 -u " & prog
    of "julia": "julia --startup-file=no --history-file=no " & prog
    else: "bash --norc --noprofile " & prog
  let (printout, _) = execCmdEx("cd " & quoteShell(dir) & " && " & cmd)
  result = batchOutputs(printout, bodies.len)
  removeDir(dir)

suite "blocks":
  let doc = """#+PROPERTY: header-args:R :session main
#+name: load
#+begin_src R
x <- c(1.5, 2.5)
#+end_src

#+RESULTS[0123456789ab]:

#+begin_src R :depends load
mean(x)
#+end_src

#+RESULTS:
: [1] 2
""".splitLines

  test "document defaults apply; names and dependencies":
    let bs = documentBlocks(doc)
    check bs.len == 2
    check bs[0].session == "main" and bs[1].session == "main"
    check bs[0].name == "load" and bs[1].depends == @["load"]
    check bs[0].hash.len == 12

  test "a stored hash that is not the current one is stale":
    let bs = documentBlocks(doc)
    check bs[0].stale                    # made by other code
    check not bs[1].stale                # no stored hash: cannot tell
    var fixed = doc
    fixed[5] = "#+RESULTS[" & bs[0].hash & "]:"
    check not documentBlocks(fixed)[0].stale

  test "editing a dependency changes the dependent's hash":
    let before = documentBlocks(doc)[1].hash
    var edited = doc
    edited[3] = "x <- c(1.5, 3.5)"
    check documentBlocks(edited)[1].hash != before

suite "settings":
  test "the block's header wins over #+header: lines and document defaults":
    let lines = """#+PROPERTY: header-args:R :session doc :width 5
#+header: :width 7 :height 4
#+begin_src R :session mine :file fig/a.png
plot(1)
#+end_src""".splitLines
    let s = blockSettings(lines, 2)
    check s.session == "mine" and s.width == "7" and s.height == "4"
    check s.fileOut == "fig/a.png" and s.figureDevice == "png"
    let code = s.runCode("plot(1)")
    check code.startsWith("dir.create(dirname(\"fig/a.png\")") and "png(\"fig/a.png\", width=7, height=4)" in code
    check code.strip.endsWith("try(dev.off(), silent=TRUE)")

  test "remote runs and blocks never to run":
    let lines = @["#+begin_src R :dir /ssh:me@hpc:/scratch", "1", "#+end_src",
                  "#+begin_src python :ssh hpc", "1", "#+end_src",
                  "#+begin_src R :eval no", "1", "#+end_src"]
    check blockSettings(lines, 0).remote and blockSettings(lines, 0).host == "me@hpc"
    check blockSettings(lines, 3).remote
    check blockSettings(lines, 6).never and not blockSettings(lines, 6).remote

suite "results":
  test "what is written reads back as the printout that made it":
    let outp = "[1] 0.41\n\n  a b\n1 2 3"
    for (raw, drawer, kind) in [(false, false, rkText), (true, true, rkDrawer)]:
      let lines = @["#+RESULTS[abc]:"] & resultLines(outp, "", raw, drawer)
      let r = storedResult(lines, 0)
      check r.kind == kind and r.text == outp
    let raw = @["#+RESULTS:"] & resultLines("| a | 1 |\n| b | 2 |", "", true)
    check storedResult(raw, 0).text == "| a | 1 |\n| b | 2 |"
    let fig = @["#+RESULTS:"] & resultLines("", "fig/a.png", false)
    check storedResult(fig, 0) == StoredResult(kind: rkFile, text: "fig/a.png", line: 0)

  test "org-babel's own forms: an example block and a table":
    let ex = @["#+RESULTS:", "#+begin_example", "line 1", "", "line 3", "#+end_example"]
    check storedResult(ex, 0).text == "line 1\n\nline 3"
    let tab = @["#+RESULTS:", "| 1 | 2.5 |", "| 3 | 4.5 |", "", "* Next"]
    check storedResult(tab, 0).kind == rkTable and storedResult(tab, 0).text == "| 1 | 2.5 |\n| 3 | 4.5 |"

  test "a printout is cleaned as a terminal shows it":
    check cleanOutput("\e[31mred\e[0m\nstep 1\rstep 2\rdone") == "red\ndone"

suite "batch runs (the drivers, one process per session)":
  test "R: visible values printed, state kept, an error reported and the run goes on":
    if findExe("Rscript").len == 0: skip()
    else:
      let o = runBatch("r", @["x <- 2.5\nx * 2", "stop('boom')\n3 + 1", "invisible(7)\ny <- x"])
      check o[0] == "[1] 5"
      check "Error: boom" in o[1] and "[1] 4" in o[1]
      check o[2] == ""

  test "Python: what it prints; a traceback on an error":
    if findExe("python3").len == 0: skip()
    else:
      let o = runBatch("python", @["x = 2.5\nprint(x * 2)", "x + 1", "raise ValueError('boom')"])
      check o[0] == "5.0" and o[1] == ""
      check "ValueError: boom" in o[2]

  test "Julia: values the REPL shows, not after a ';', errors reported":
    if findExe("julia").len == 0: skip()
    else:
      let o = runBatch("julia", @["x = 2.5\nx * 2", "y = 3;\nnothing", "error(\"boom\")\nx + 1"])
      check o[0] == "2.5\n5.0"
      check o[1] == ""
      check "ERROR: boom" in o[2] and "3.5" in o[2]

  test "bash: sourced, stderr with stdout":
    let o = runBatch("bash", @["X=4\necho $X", "echo oops >&2"])
    check o[0] == "4" and o[1] == "oops"
