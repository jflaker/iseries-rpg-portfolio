# iSeries RPG / RPGLE / CL / CLLE Portfolio

A work-sample portfolio of IBM iSeries (AS/400, now IBM i) source code that **Jeffrey Flaker** wrote and/or maintained over a long career in IBM i development and IT support (in IT since 1990). This repository showcases his work.

Resume: <https://jflaker.github.io/resume/>

> **About this code.** All of it is historical, from before 2007. It comes from a company that has been out of business since about 2007, so it contains no proprietary content, and it is shared only to showcase Jeffrey's work. Nothing here has been tested or maintained since, and it is not meant to be dropped into a modern system. Personal names (other than mine), internal host names, e-mail addresses, IP addresses, credentials and the former employer's name were removed or replaced with `*REDACTED*` / `*COMPANY*` placeholders.

## What is in the repository

| Folder | Language | Members |
|---|---|---|
| `rpg/` | RPG III / RPG/400 (fixed format) | 75 |
| `rpgle/` | RPG IV / ILE RPG (`.rpgle`, plus `.sqlrpgle` with embedded SQL: 20) | 57 |
| `cl/` | CL programs (OPM) | 43 |
| `clle/` | ILE CL | 1 |
| `cmd/` | CL command definition source | 1 |
| `dds/pf/` | DDS physical files | 22 |
| `dds/lf/` | DDS logical files | 31 |
| `dds/dspf/` | DDS display files (screens and subfiles) | 52 |
| **Total** | | **282** |

File names are the original source-member names; the extension shows the source type. Members were exported from source physical files as plain text.

## Highlighted programs

| Program | Type | What it does |
|---|---|---|
| [`CHKAUTHR`](rpgle/CHKAUTHR.rpgle) | ILE RPG module | Program- and function-level security: looks up a user's authority in a file, adds unknown users as not allowed, and can return a web page saying the user is not authorized. |
| [`CRTCGIKEY`](rpgle/CRTCGIKEY.rpgle) / [`CHKCGIKEY`](rpgle/CHKCGIKEY.sqlrpgle) | ILE RPG (CGI) | Create a random security key so a CGI page cannot be bookmarked, and remove the key again. |
| [`PMSMAINTW`](rpgle/PMSMAINTW.rpgle) | ILE RPG (CGI) | Web maintenance of the status, user and department files of an in-house request-tracking application. |
| [`PROMIS`](rpgle/PROMIS.sqlrpgle), [`PMSTSKDTL`](rpgle/PMSTSKDTL.sqlrpgle) | ILE RPG + SQL (CGI) | Build HTML pages for request and task detail in that application. |
| [`ERRUSRR`](rpgle/ERRUSRR.rpgle), [`PGMUSRR`](rpgle/PGMUSRR.rpgle), [`MONJOBR`](rpgle/MONJOBR.rpgle) | ILE RPG | Maintenance programs for the error-notification, program-user and job-monitor files, each with a subfile display (`ERRUSRD`, `PGMUSRD`, `MONJOBD`). |
| [`STRFILR`](rpgle/STRFILR.sqlrpgle) | ILE RPG + SQL | Store file maintenance screen built from four subfiles. |
| [`GOTSALESR`](rpgle/GOTSALESR.sqlrpgle) | ILE RPG + SQL | Skips unnecessary sales-retrieval tasks by checking which sales data has already arrived. |
| [`CHKSODR`](rpgle/CHKSODR.rpgle), [`CHKBOOT`](rpgle/CHKBOOT.rpgle) | ILE RPG | Check when a store finished its start-of-day processing, and when a store NT server last did an IPL. |
| [`DIRINQR`](rpgle/DIRINQR.sqlrpgle), [`DIRINQRPT`](rpgle/DIRINQRPT.rpgle), [`PCDIRPROCR`](rpgle/PCDIRPROCR.sqlrpgle) | ILE RPG + SQL | Process raw directory listings from store PCs, inquire on them and print a directory comparison report. |
| [`RGZINQR`](rpgle/RGZINQR.sqlrpgle), [`RGZLIBR`](rpgle/RGZLIBR.sqlrpgle), [`RGZMONR`](rpgle/RGZMONR.sqlrpgle), [`REORGFILE`](cmd/REORGFILE.cmd) | ILE RPG, CL, CMD, DDS | A file-reorganization toolset: a command, CL driver and validity checker (`REORGFILC`, `REORGFILV`), work files, and an inquiry display. |
| [`TODDISPR`](rpg/TODDISPR.rpg), [`TODMAINTR`](rpg/TODMAINTR.rpg) | RPG III | "Tip of the day" display and its maintenance program, with per-user tracking. |
| [`FIX880`](rpg/FIX880.rpg), [`FIX880CL`](cl/FIX880CL.clp), [`FIX880JQ`](cl/FIX880JQ.clp) | RPG III + CL | Batch check for duplicate records in a weekly history file, submitted as a job. |
| [`CHKMASJOB`](cl/CHKMASJOB.clp), [`CHKNSMGRCL`](cl/CHKNSMGRCL.clp), [`CHKDIALCL`](cl/CHKDIALCL.clp) | CL | Monitors that check required server jobs are active (or keep a connection alive). |
| [`DLTSAVSPLF`](cl/DLTSAVSPLF.clp), [`DLTQHSTCL`](cl/DLTQHSTCL.clp), [`DLTPOSARC`](cl/DLTPOSARC.clp) | CL | Housekeeping: clean up saved spooled files, delete QHST history files, and clear POS archive files. |
| [`GETDIRCL`](cl/GETDIRCL.clp), [`GETALLDIR`](cl/GETALLDIR.clp) | CL | Retrieve directory listings from the stores. |
| [`POLLSETUPC`](cl/POLLSETUPC.clp), [`POLLSPAWNC`](cl/POLLSPAWNC.clp), [`POLLSLSCL`](cl/POLLSLSCL.clp) | CL | Set up the polling run, spawn the polling programs, and report the percentage of store sales retrieved. |
| [`qwcrssts`](cl/qwcrssts.clp) | CL | CPU utilization monitor (written 2005). |

## Web programming with CGIDEV2

Many of the ILE RPG programs in `rpgle/` are CGI programs that build dynamic web pages. They use **CGIDEV2**, the open-source IBM i CGI toolkit from Easy400 ([easy400.net](http://www.easy400.net)), which lets RPGLE programs read form input and fill HTML templates. The programs `/COPY` the CGIDEV2 copybooks (for example `HSPECS`, `PROTOTYPEB`, `USEC`) and load their pages from an HTML source file (`HTMLSRC`). They typically read the browser input with `ZHBGETVAR`, set template variables with `UPDHTMLVAR`, and write each page section with `WRTSECTION`.

Examples in this repository:

- [`PMSMAINTW`](rpgle/PMSMAINTW.rpgle): web maintenance of status, user and department files.
- [`PMSTSKDTL`](rpgle/PMSTSKDTL.sqlrpgle), [`PMSTSKUPD`](rpgle/PMSTSKUPD.sqlrpgle) and [`PROMIS`](rpgle/PROMIS.sqlrpgle): task detail pages, task updates, and request detail pages, using embedded SQL.
- [`IPSTRTW`](rpgle/IPSTRTW.rpgle): a web maintenance page for store IP address data.
- [`BVALSRCH`](rpgle/BVALSRCH.sqlrpgle) and [`PMSBVALM`](rpgle/PMSBVALM.sqlrpgle): search and list pages driven by an HTML form.
- [`CHKAUTHR`](rpgle/CHKAUTHR.rpgle), [`CRTCGIKEY`](rpgle/CRTCGIKEY.rpgle), [`CHKCGIKEY`](rpgle/CHKCGIKEY.sqlrpgle): per-user authorization and random page keys for the web programs.

## Dependencies

- **CGIDEV2** (Easy400, [easy400.net](http://www.easy400.net)): third-party open-source toolkit, not my code and not included here. The copybooks and templates it supplies (`HSPECS`, `HSPECSBND`, `PROTOTYPEB`, `USEC`, `TEMPLATE*`) are left out.
- The HTML templates the web programs load (`HTMLSRC`) are **not included** in this repository.

## Skills shown

Only what is actually in the code:

- **RPG III and RPG IV / ILE RPG**: fixed-format specs, KLIST/CHAIN/SETLL/READ file I/O, indicators, data structures, compile-time arrays, subroutines, `*ENTRY PLIST` parameter passing, ILE modules.
- **Embedded SQL** in ILE RPG (20 `.sqlrpgle` members).
- **Interactive 5250 programming**: DDS display files (52 of them) with subfile logic in about 48 members, error messages, function keys.
- **Web (CGI) programming in ILE RPG with CGIDEV2**: dynamic HTML output from templates, form input handling, security keys and per-user authorization (see above).
- **DDS** for physical and logical files (keyed and joined access paths).
- **CL / ILE CL**: message monitoring (`MONMSG`), job submission, file overrides, data areas, FTP automation, `QCMDEXC`, job and system monitors, operations housekeeping.
- **Operations tooling**: file reorganization, purge and history programs, monitoring and polling jobs.

## Notes

- Source is as it was exported, apart from the redactions above and conversion to plain ASCII text with LF line endings.
- There are no compiled objects, binaries or data files in this repository.
- This is a historical work sample shared for portfolio purposes. All rights reserved; no open-source licence is granted.
