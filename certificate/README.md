# C175 lab certificate (prototype, Dec 2026)

Sign-in / sign-out functions that record when a student worked
on a lab and print a "work certificate" at the end of the knitted
lab. Not a cheating detector: a visible record plus a warning if
anyone tampers with the functions.

## Files

- `c175_certificate.R` -- the functions. Loaded from GitHub at
  sign-in, so students' local copies don't matter.
- `lab_00_certificate_test.Rmd` -- made-up test lab (doubling
  times) with sign-in as first chunk, sign-out as last chunk,
  and a note to AI assistants at the top.

## What it records

Each sign-in and sign-out (interactive run or knit): DataHub
user name, time, lab, file fingerprint (md5) and size. Kept in
`~/.c175/<lab>_log.csv` and, once configured, sent to the
instructor's Google Form (server timestamp, not editable by
students).

Sign-out warns on screen, in the certificate, and in the record
if: there was no sign-in this session; the functions were
redefined after sign-in; or the loaded copy differs from the
official copy on GitHub.

## Tested locally (2026-12-17)

Fake DataHub user, local-only mode: knit gives certificate with
Integrity OK; redefining a function after sign-in, sourcing a
modified copy, and signing out without signing in each give the
warning.

## Next steps

1. Josh: make a Google Form with four short-answer questions:
   user, event, detail, fingerprint. Get a pre-filled link
   (form menu > "Get pre-filled link", type anything, copy) and
   send it to Claude; that link contains the entry ids.
2. Claude: put the form URL and entry ids in `c175_config`,
   test that records arrive.
3. Push `certificate/` and the test lab to a `cert-test` branch
   of josh-goldstein-git/econ_demog_c175 (students pull `main`).
4. Josh: open the DataHub link for the branch, run the lab, try
   to break it, check the form's responses sheet.

## Known gaps before real use

- The official URL can be overridden by an environment variable
  (for testing); hard-code it for the real version.
- A student can delete the sign-out chunk: the certificate is
  then simply missing, which GSIs can see.
- Records show time passing, not thinking: pair with in-class
  lab-check clicker questions.
