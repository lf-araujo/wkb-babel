## Running a session's blocks non-interactively: the same driver a live REPL
## is primed with, then one run call per block in order, in a single program
## (one process = one session). Cartouche's Reproduce runs this in its
## sandbox; the printout is split back into each block's output by the
## markers, exactly as a live session's is.

import std/strutils
import ./[drivers, results]

proc nonceOf(k: int): string =
  ## Block k's marker nonce; the trailing "x" keeps "B1x" out of "B10x".
  "B" & $k & "x"

proc scriptExt*(lang: string): string =
  ## The extension of a program file in `lang` ("" when no driver).
  case lang.toLowerAscii
  of "r": ".R"
  of "python", "python3", "py": ".py"
  of "julia", "jl": ".jl"
  of "bash", "sh", "shell": ".sh"
  else: ""

proc batchProgram*(d: Driver; blockFiles: openArray[string]): string =
  ## The program running `blockFiles` (each a block's code, in order) through
  ## the driver, as one session.
  result = d.prime & "\n"
  for k, f in blockFiles:
    result.add d.run.replace("{file}", f).replace("{nonce}", nonceOf(k))

proc batchOutputs*(printout: string; n: int): seq[string] =
  ## Each block's output, cleaned as it would be written to #+RESULTS. A block
  ## whose BEGIN marker never came (the program died before it) gets "".
  for k in 0 ..< n:
    let b = markerBegin & " " & nonceOf(k)
    if b notin printout:
      result.add ""
    else:
      result.add cleanOutput(extractOutput(printout, b, markerEnd & " " & nonceOf(k)))

proc started*(printout: string; k: int): bool =
  ## Whether block k began running at all.
  markerBegin & " " & nonceOf(k) in printout
