## The run drivers: how each language's session runs a block and marks its
## output. wkbenchless primes its live REPLs with these; Cartouche's Reproduce
## runs the same functions non-interactively (see batch.nim), so a block's
## output is produced the same way in both -- the output between this run's
## BEGIN and END markers is the block's result.
##
## R evaluates the block expression by expression (as ESS sends top-level
## forms): a visible value is printed, an error reported ("Error: ...") and
## the rest of the block still runs. Python execs the block in the session's
## globals (only what it prints is output; a traceback on an error). Julia
## evaluates expression by expression in Main and shows a value the REPL would
## show (not `nothing`, not after a trailing `;`), reporting errors ("ERROR:
## ...") and going on. bash sources the block, stderr with stdout.

import std/strutils

type
  Driver* = object
    prime*: string   ## defines the run function in the session
    ready*: string   ## prints the ready ping ("WKBDRV" "xREADY")
    run*: string     ## one run: "{file}" and "{nonce}" filled in
    quit*: string
    reset*: string   ## sent after an interrupt, to undo what a run left half-done

const
  markerBegin* = "__WKBDRV_BOR__"
  markerEnd* = "__WKBDRV_END__"
  readyToken* = "WKBDRVxREADY"    ## a session's driver is in place (each `ready` prints it)

const rDriver* = Driver(
  prime: ".wkbdrv_run <- function(path, nonce) { cat(paste0(\"__WKBDRV\",\"_BOR__\"), nonce, \"\\n\"); " &
           "options(warn=1); " &
           "._ex <- tryCatch(parse(path), error=function(e) { cat(\"Error:\",conditionMessage(e),\"\\n\"); expression() }); " &
           "for (._e in ._ex) tryCatch({ ._v <- withVisible(eval(._e, envir=globalenv())); if (._v$visible) print(._v$value) }, " &
           "error=function(e) cat(\"Error:\",conditionMessage(e),\"\\n\")); " &
           "cat(paste0(\"\\n__WKBDRV\",\"_END__\"), nonce, \"\\n\"); flush(stdout()) }\n",
  ready: "cat(paste0(\"WKBDRVx\",\"READY\"),\"\\n\")\n",
  run: ".wkbdrv_run(\"{file}\",\"{nonce}\")\n",
  quit: "q('no')\n",
  reset: "try(sink(type=\"message\"), silent=TRUE); while (sink.number() > 0) sink()\n",
)

const pyDriver* = Driver(
  prime: "import sys as _sys, traceback as _tb\n" &
           "def _wkbdrv_run(path, nonce):\n" &
           "    print('__WKBDRV' '_BOR__', nonce)\n" &
           "    try:\n" &
           "        exec(compile(open(path).read(),path,'exec'), globals())\n" &
           "    except Exception:\n" &
           "        _tb.print_exc(file=_sys.stdout)\n" &
           "    print('\\n__WKBDRV' '_END__', nonce)\n" &
           "    _sys.stdout.flush()\n" &
           "\n",
  ready: "print('WKBDRV' 'xREADY')\n",
  run: "_wkbdrv_run('{file}','{nonce}')\n",
  quit: "exit()\n",
  reset: "",
)

const bashDriver* = Driver(
  prime: "wkbdrv_run() { echo \"__WKBDRV\"\"_BOR__\" \"$2\"; source \"$1\" 2>&1; echo \"__WKBDRV\"\"_END__\" \"$2\"; }\n",
  ready: "echo \"WKBDRV\"\"xREADY\"\n",
  run: "wkbdrv_run '{file}' '{nonce}'\n",
  quit: "exit\n",
  reset: "",
)

const juliaDriver* = Driver(
  # Expression by expression, as the REPL takes them: parse the next one from
  # the source (Meta.parse with a position), eval it in Main, show its value
  # as the REPL would -- text/plain, limited like a terminal -- unless it is
  # `nothing` or its source ends with `;`. An error is reported and the run
  # goes on with the next expression, like R's driver.
  prime: "import REPL as _wkbREPL\n" &
         "function _wkbdrv_run(path, nonce)\n" &
         "    println(\"__WKBDRV\" * \"_BOR__ \", nonce)\n" &
         "    src = read(path, String)\n" &
         "    pos = 1\n" &
         "    while pos <= ncodeunits(src)\n" &
         "        local ex, next\n" &
         "        try\n" &
         "            ex, next = Meta.parse(src, pos; raise = true)\n" &
         "        catch e\n" &
         "            println(\"ERROR: \", sprint(showerror, e)); break\n" &
         "        end\n" &
         "        ex === nothing && break\n" &
         "        quiet = _wkbREPL.ends_with_semicolon(src[pos:prevind(src, next)])\n" &
         "        pos = next\n" &
         "        try\n" &
         "            v = Core.eval(Main, ex)\n" &
         "            if v !== nothing && !quiet\n" &
         "                show(IOContext(stdout, :limit => true), MIME\"text/plain\"(), v); println()\n" &
         "            end\n" &
         "        catch e\n" &
         "            println(\"ERROR: \", sprint(showerror, e))\n" &
         "        end\n" &
         "    end\n" &
         "    println(\"\\n__WKBDRV\" * \"_END__ \", nonce)\n" &
         "    flush(stdout)\n" &
         "end\n",
  ready: "println(\"WKBDRV\" * \"xREADY\")\n",
  run: "_wkbdrv_run(\"{file}\", \"{nonce}\")\n",
  quit: "exit()\n",
  reset: "",
)

proc driverFor*(lang: string): (bool, Driver) =
  ## The driver for a block's language (org names: "r"/"R", "python",
  ## "julia", "sh"/"bash"/"shell"); false when there is none.
  case lang.toLowerAscii
  of "r": (true, rDriver)
  of "python", "python3", "py": (true, pyDriver)
  of "julia", "jl": (true, juliaDriver)
  of "bash", "sh", "shell": (true, bashDriver)
  else: (false, Driver())

proc extractOutput*(acc, beginTok, endTok: string): string =
  ## The lines between this run's BEGIN and END markers, trailing blanks dropped.
  var lines: seq[string]
  var collecting = false
  for raw in acc.split('\n'):
    let line = raw.strip(leading = false, trailing = true, chars = {'\r'})
    if endTok in line: break
    if collecting: lines.add(line)
    if beginTok in line: collecting = true
  while lines.len > 0 and strutils.strip(lines[^1]) == "": lines.setLen(lines.len - 1)
  lines.join("\n")
