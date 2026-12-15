             PGM
 /*----------------------------------------------------------*/
 /*   PROGRAM ID SECTION : DLTPOSARC                         */
 /*                                                          */
 /*   DATE WRITTEN       :                                   */
 /*   WRITTEN BY         : JEFF FLAKER                       */
 /*   PROGRAM FUNCTION   : CLEAR POS ARCHIVE FILES           */
 /*                        GREATER THAN TEN DAYS OLD         */
 /*----------------------------------------------------------*/
 /*        DECLARE VARIABLES                                 */
 /*----------------------------------------------------------*/
             DCL        VAR(&DATENOWCHR) TYPE(*CHAR) LEN(6)
             DCL        VAR(&DATENOWDEC) TYPE(*DEC) LEN(8 0)
             DCL        VAR(&DATENOWDC1) TYPE(*DEC) LEN(8 0)
             DCL        VAR(&DATEDIFF) TYPE(*DEC) LEN(6 0)
             DCL        VAR(&ENDDATE) TYPE(*DEC) LEN(8 0)
             DCL        VAR(&DATEOUT) TYPE(*DEC) LEN(8 0)
             DCL        VAR(&DLTLNK) TYPE(*CHAR) LEN(50)
             DCL        VAR(&DATEOUTCHR) TYPE(*CHAR) LEN(8)
             DCLF       FILE(LIST)
 /*----------------------------------------------------------*/
 /*        MAIN PROGRAM                                      */
 /*----------------------------------------------------------*/
             RTVSYSVAL  SYSVAL(QDATE) RTNVAR(&DATENOWCHR)
             CHGVAR     VAR(&DATENOWDEC) VALUE(&DATENOWCHR)

             CRTDTAARA  DTAARA(LNTPROD/ARCHIVEPRG) TYPE(*DEC) LEN(2 +
                          0) VALUE(15)
             MONMSG     MSGID(CPF0000)

             RTVDTAARA  DTAARA(LNTPROD/ARCHIVEPRG) RTNVAR(&DATEDIFF)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(END))

             CALL       PGM(DATCHG) PARM(&DATENOWDEC 'MDY' 'MDY' +
                          &DATENOWDC1)

             CALL       PGM(DATE05) PARM(&DATENOWDC1 &ENDDATE +
                          &DATEDIFF)
             CHGVAR     VAR(&DATEOUTCHR) VALUE(&ENDDATE)

             CALL       PGM(DATCHG) PARM(&ENDDATE 'MDY' 'YMD' +
                          &DATEOUT)
             CHGVAR     VAR(&DATEOUTCHR) VALUE(&DATEOUT)

             CHGVAR     VAR(&DATENOWCHR) VALUE(%SST(&DATEOUTCHR 3 6))
/*+++++++++++++++++++++++++++++++++++++++++++++++++++++*/
             CRTPF      FILE(QTEMP/LIST) RCDLEN(80)
             MONMSG     MSGID(CPF0000)

             OVRPRTF    FILE(QSYSPRT) OUTQ(QPRINT)
             DSPLNK     OBJ('/qlansrv/netdrive/archive/*') +
                          OUTPUT(*PRINT)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(END))

             CPYSPLF    FILE(QSYSPRT) TOFILE(QTEMP/LIST) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(END))

             DLTSPLF    FILE(QSYSPRT) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)

             OVRDBF     FILE(LIST) TOFILE(QTEMP/LIST) POSITION(*RRN 9)

             /*============*/
             /*  READ FILE */
             /*============*/

 READ:       RCVF
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(END))
           /*===*/
             IF         COND((%SST(&LIST 3 1) *GE '0') *AND +
                          (%SST(&LIST 3 1) *LE '9')) THEN(DO)
           /*===*/
             IF         COND(%SST(&LIST 2 6) *LE &DATENOWCHR) THEN(DO)
             CHGVAR     VAR(&DLTLNK) +
                          VALUE('/QLANSRV/NETDRIVE/ARCHIVE/' *TCAT +
                          %SST(&LIST 2 6) *TCAT '/*')
             RMVLNK     OBJLNK(&DLTLNK)
             MONMSG     MSGID(CPF0000)
             CHGVAR     VAR(&DLTLNK) +
                          VALUE('/QLANSRV/NETDRIVE/ARCHIVE/' *TCAT +
                          %SST(&LIST 2 6) *TCAT '*')

             RMVDIR     DIR(&DLTLNK) RMVLNK(*YES)
             MONMSG     MSGID(CPF0000)
             ENDDO
           /*===*/
             ENDDO
             GOTO       CMDLBL(READ)
 END:        ENDPGM
