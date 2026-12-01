# Org src blocks run the wkbenchless way: parsing, content hashes and
# staleness, run settings, the R / Python / Julia / bash drivers, #+RESULTS
# written and read back, and batch runs (Cartouche's Reproduce).

version       = "0.1.0"
author        = "Luis F. Araujo"
description   = "Org src blocks the wkbenchless way: hashes, drivers, results, batch runs"
license       = "MIT"
srcDir        = "src"

requires "nim >= 2.0.0"
requires "checksums"
