/*===================================================================*/
/*===================================================================*/
/*                                                                   */
/*                 |*COMPANY*                                       |*/
/*                                                                   */
/*===================================================================*/
/*===================================================================*/
/*                                                                   */
/*        PROGRAM NAME..:  RF7044JQ                                 |*/
/*        DATE CREATED..:  1996-12-09                               |*/
/*        S. R. NUMBER..:  6284                                     |*/
/*        WRITTEN BY....:  *REDACTED*                                  |*/
/*        DESCRIPTION...:  MAN REC     AUDIT   SUMMARY              |*/
/*                                                                   */
/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */
/* * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * * */
/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */
/*                                                                   */
/*        DATE MODIFIED.: 2000-05-11                                |*/
/*        S. R. NUMBER..: 9392                                      |*/
/*        CHANGED BY....: SXC                                       |*/
/*        DESCRIPTION...: MOD TO SHOW RETAIL ON REPORT AND SET SKUS |*/
/*                                                                   */
/*        DATE MODIFIED.: 2002-02-20                                |*/
/*        S. R. NUMBER..: STRCONVJDA                                |*/
/*        CHANGED BY....: *REDACTED*                                |*/
/*        DESCRIPTION...: CHG STR/WHS TO 4 DIGITS                   |*/
/*                                                                   */
/*        DATE MODIFIED.: 2002-03-21                                |*/
/*        S. R. NUMBER..: STONE                                      */
/*        CHANGED BY....: JEFF FLAKER                               |*/
/*        DESCRIPTION...: STORE NUMBER EXPANSION                    |*/
/*        DESCRIPTION...: RECOMPILE ONLY                            |*/
/*                                                                   */
/*        DATE MODIFIED.: 2002-04-22                                |*/
/*        S. R. NUMBER..: STONE                                      */
/*        CHANGED BY....: LXS                                       |*/
/*        DESCRIPTION...: STORE NUMBER EXPANSION PROJECT            |*/
/*                                                                   */
/*        DATE MODIFIED.: 2004-02-02                                |*/
/*        S. R. NUMBER..: UPC Expansion                             |*/
/*        CHANGED BY....: LXS                                       |*/
/*        DESCRIPTION...: Re-compile only.                          |*/
/*                                                                  |*/
/*===================================================================*/
             PGM        PARM(&WHS &FDT &TDT)

             DCL        VAR(&WHS) TYPE(*CHAR) LEN(4)
             DCL        VAR(&FDT) TYPE(*CHAR) LEN(8)
             DCL        VAR(&TDT) TYPE(*CHAR) LEN(8)
             DCL        VAR(&MBR) TYPE(*CHAR) LEN(8)

             CALL       PGM(MBRGET) PARM(&MBR)

/* SUMMARY REPORT */

             CALL       PGM(ADDMBR) PARM('MANSUMPF' &MBR)
             CALL       PGM(ADDMBR) PARM('WRKMADPF' &MBR)

             CPYF       FROMFILE(MANAUDL2) TOFILE(WRKMADPF) +
                          TOMBR(&MBR) MBROPT(*ADD) FROMKEY(*BLDKEY +
                          (&WHS &FDT)) TOKEY(*BLDKEY (&WHS &TDT)) +
                          FMTOPT(*MAP)
             MONMSG     MSGID(CPF0000)

             OVRDBF     FILE(MANSUMPF) MBR(&MBR)
             OVRDBF     FILE(WRKMADPF) MBR(&MBR)

             CALL       PGM(RF7045) PARM(&WHS &FDT &TDT)

             CALL       PGM(RF7046) PARM(&WHS &FDT &TDT)

/* DETAIL REPORT */

             CALL       PGM(ADDMBR) PARM('MANDTLPF' &MBR)
             OVRDBF     FILE(MANDTLPF) MBR(&MBR)

             CALL       PGM(RF7047) PARM(&WHS &FDT &TDT)
             CALL       PGM(RF7048) PARM(&WHS &FDT &TDT)
             DLTOVR     FILE(*ALL)

             RMVM       FILE(MANSUMPF) MBR(&MBR)
             RMVM       FILE(MANDTLPF) MBR(&MBR)
             RMVM       FILE(WRKMADPF) MBR(&MBR)

             ENDPGM
