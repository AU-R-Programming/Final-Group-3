# Bug Log

## Check notes (setup)

- Nov 30: `devtools::check()` gave the NOTE "checking for future file timestamps ... unable to verify current time".
  Cause: check tries to reach an online time server, and the request failed on my machine. Not a package problem.
  Fix: added `_R_CHECK_SYSTEM_CLOCK_=0` to my `.Renviron` (local setting only, not part of the package).
