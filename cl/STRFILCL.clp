             PGM        PARM(&FILSYS)
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : STRFILCL                          */
         /*                                                          */
         /*   DATE WRITTEN       : 07/05/00                          */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&FILSYS) TYPE(*CHAR) LEN(2)

             DCL        VAR(&DIR) TYPE(*CHAR) LEN(10)

             DCL        VAR(&FILEN) TYPE(*CHAR) LEN(10)
             DCL        VAR(&MBR) TYPE(*CHAR) LEN(15)
             DCL        VAR(&TYPE) TYPE(*CHAR) LEN(4)
             DCLF       FILE(DIRLSTPF)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             DLTF       FILE(QTEMP/DIRLSTPF)
             MONMSG     MSGID(CPF0000)

             CPYF       FROMFILE(DIRLSTPF) TOFILE(QTEMP/DIRLSTPF) +
                          MBROPT(*ADD) CRTFILE(*YES) FROMRCD(1) +
                          TORCD(1)
             MONMSG     MSGID(CPF0000)

             RMVM       FILE(QTEMP/DIRLSTPF) MBR(*ALL)
             MONMSG     MSGID(CPF0000)
             CHGPF      FILE(QTEMP/DIRLSTPF) MAXMBRS(*NOMAX)
             MONMSG     MSGID(CPF0000)

         /*----------------------------------------------------------*/
             DLTF       FILE(QTEMP/DIRLSTPF2)
             MONMSG     MSGID(CPF0000)

             CRTPF      FILE(QTEMP/DIRLSTPF2) RCDLEN(31) MBR(*NONE) +
                          MAXMBRS(*NOMAX)
             MONMSG     MSGID(CPF0000)

             IF         COND(&FILSYS = 'NT') THEN(CHGVAR VAR(&DIR) +
                          VALUE('STRMAINT'))
             IF         COND(&FILSYS = 'GR') THEN(CHGVAR VAR(&DIR) +
                          VALUE('GRMAINT'))

             DSPLNK     OBJ('/' *CAT &DIR *TCAT '/*') OUTPUT(*PRINT) +
                          DETAIL(*BASIC) DSPOPT(*ALL)
             CPYSPLF    FILE(QSYSPRT) TOFILE(QTEMP/DIRLSTPF) +
                          SPLNBR(*LAST) TOMBR(DIRLIST)
             DLTSPLF    FILE(QSYSPRT) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)

             OVRDBF     FILE(DIRLSTPF) TOFILE(QTEMP/DIRLSTPF) +
                          MBR(DIRLIST) POSITION(*RRN 11) OVRSCOPE(*JOB)
         /*----------------------------------------------------------*/
 READ1:      RCVF
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(CALLPGM))

             DSPLNK     OBJ('/' *TCAT &DIR *TCAT '/' *TCAT &NAME +
                          *TCAT '/*') OUTPUT(*PRINT) DETAIL(*BASIC) +
                          DSPOPT(*ALL)
             MONMSG     MSGID(CPF0000)
             CPYSPLF    FILE(QSYSPRT) TOFILE(QTEMP/DIRLSTPF2) +
                          SPLNBR(*LAST) TOMBR(&NAME)
             MONMSG     MSGID(CPF0000)
             DLTSPLF    FILE(QSYSPRT) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)
             GOTO       CMDLBL(READ1)

 CALLPGM:    DLTOVR     FILE(*ALL) LVL(*JOB)

             CPYF       FROMFILE(QTEMP/DIRLSTPF2) +
                          TOFILE(QTEMP/DIRLSTPF) FROMMBR(*ALL) +
                          TOMBR(*FROMMBR) MBROPT(*REPLACE) +
                          FMTOPT(*NOCHK)

             OVRDBF     FILE(DIRLSTPF) TOFILE(QTEMP/DIRLSTPF) +
                          MBR(DIRLIST) POSITION(*RRN 11) OVRSCOPE(*JOB)
             CALL       PGM(STRFILR) PARM(&FILSYS)
             DLTOVR     FILE(*ALL) LVL(*JOB)
         /*----------------------------------------------------------*/
 ENDCLPGM:   ENDPGM
