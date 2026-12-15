             PGM        PARM(&STRNUM)
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : DLTSAVSPLF                        */
         /*                                                          */
         /*   DATE WRITTEN       : |04|20|2000|                      */
         /*   WRITTEN BY         : JEFFREY FLAKER                    */
         /*   PROGRAM FUNCTION   : CLEAN UP SAV SPLF AT THE STORES   */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&SYSNAME) TYPE(*CHAR) LEN(10)

             DCL        VAR(&FILEN) TYPE(*CHAR) LEN(10)
             DCL        VAR(&USRID) TYPE(*CHAR) LEN(10)
             DCL        VAR(&USRDTA) TYPE(*CHAR) LEN(10)
             DCL        VAR(&FILE#) TYPE(*DEC) LEN(4 0)
             DCL        VAR(&JOBN) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOB#) TYPE(*CHAR) LEN(6)
             DCL        VAR(&FILDAT) TYPE(*CHAR) LEN(8)
             DCL        VAR(&STATUS) TYPE(*CHAR) LEN(3)

             DCL        VAR(&MM) TYPE(*CHAR) LEN(2)
             DCL        VAR(&DD) TYPE(*CHAR) LEN(2)
             DCL        VAR(&YY) TYPE(*CHAR) LEN(2)
             DCL        VAR(&DATEIN) TYPE(*CHAR) LEN(6)
             DCL        VAR(&DELETE) TYPE(*CHAR) LEN(1)

             DCL        VAR(&STRNUM) TYPE(*CHAR) LEN(5)
             DCL        VAR(&PRTQ) TYPE(*CHAR) LEN(10)
             DCLF       FILE(PRINTF)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             MONMSG     MSGID(CPF0000)
             RTVNETA    SYSNAME(&SYSNAME)
             CHGJOB     OUTQ(QPRINTS) JOBMSGQFL(*WRAP)

             IF         COND(&SYSNAME *EQ '*COMPANY*') THEN(DO)
             IF         COND(&STRNUM *EQ ' ') THEN(GOTO +
                          CMDLBL(ENDCLPGM))
             CHGVAR     VAR(&PRTQ) VALUE('STR' *TCAT (%SST(&STRNUM 2 +
                          4)) *TCAT 'P')

             ENDWTR     WTR(&PRTQ) OPTION(*IMMED)
             DLYJOB     DLY(2)
             STRRMTWTR  OUTQ(&PRTQ)
             ENDDO

             IF         COND(&SYSNAME = 'EDI') THEN(CHGVAR +
                          VAR(&PRTQ) VALUE('QPRINT'))

         /*----------------------------------------------------------*/
             CRTPF      FILE(QTEMP/PRINTF) RCDLEN(256) SIZE(*NOMAX)

             OVRPRTF    FILE(QPRTSPLQ) MAXRCDS(*NOMAX)
             WRKOUTQ    OUTQ(&PRTQ) OUTPUT(*PRINT)
             CPYSPLF    FILE(QPRTSPLQ) TOFILE(QTEMP/PRINTF) +
                          SPLNBR(*LAST)
             DLTSPLF    FILE(QPRTSPLQ) SELECT(*CURRENT *OUTQ)
         /*----------------------------------------------------------*/
 READ:       RCVF
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(ENDCLPGM))

             CHGVAR     VAR(&FILEN) VALUE(%SST(&PRINTF 2 10))
             CHGVAR     VAR(&USRID) VALUE(%SST(&PRINTF 13 10))
             CHGVAR     VAR(&USRDTA) VALUE(%SST(&PRINTF 24 10))
             CHGVAR     VAR(&STATUS) VALUE(%SST(&PRINTF 36 3))
             CHGVAR     VAR(&FILE#) VALUE(%SST(&PRINTF 75 4))
             CHGVAR     VAR(&JOBN) VALUE(%SST(&PRINTF 84 10))
             CHGVAR     VAR(&JOB#) VALUE(%SST(&PRINTF 95 6))
             CHGVAR     VAR(&FILDAT) VALUE(%SST(&PRINTF 102 8))

             CHGVAR     VAR(&MM) VALUE(%SST(&FILDAT 1 2))
             CHGVAR     VAR(&DD) VALUE(%SST(&FILDAT 4 2))
             CHGVAR     VAR(&YY) VALUE(%SST(&FILDAT 7 2))
             CHGVAR     VAR(&DATEIN) VALUE(&MM *CAT &DD *CAT &YY)

             CHGVAR     VAR(&DELETE) VALUE('N')

             IF         COND(&SYSNAME *EQ '*COMPANY*') THEN(CHGVAR +
                          VAR(&DELETE) VALUE('Y'))

             CALL       PGM(CHKSPLFR) PARM(&USRDTA &DATEIN &DELETE)

             IF         COND((&SYSNAME = 'EDI') *AND (&DELETE = 'Y')) +
                          THEN(DLTSPLF FILE(&FILEN) +
                          JOB(&JOB#/&USRID/&JOBN) SPLNBR(&FILE#))

             IF         COND(&SYSNAME = '*COMPANY*') THEN(DO)
             IF         COND((&STATUS = 'SAV') *AND (&DELETE = 'Y')) +
                          THEN(DLTSPLF FILE(&FILEN) +
                          JOB(&JOB#/&USRID/&JOBN) SPLNBR(&FILE#))

             IF         COND(&STATUS = 'HLD') THEN(RLSSPLF +
                          FILE(&FILEN) JOB(&JOB#/&USRID/&JOBN) +
                          SPLNBR(&FILE#))
             ENDDO
             GOTO       CMDLBL(READ)

 ENDCLPGM:   ENDPGM
