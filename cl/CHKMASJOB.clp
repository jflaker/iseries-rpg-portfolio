             PGM        PARM(&ALTSRVR)
         /*----------------------------------------------------------*/
         /*   DATE WRITTEN       : 01/14/99                          */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : CHECK SERVER MAS TO BE ACTIVE     */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&NBRRCDS) TYPE(*DEC) LEN(10 0)
             DCL        VAR(&ALTSRVR) TYPE(*CHAR) LEN(3)
             DCL        VAR(&ACTLOG) TYPE(*CHAR) LEN(1)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             MONMSG     MSGID(CPF0000)

             CHGVAR     VAR(&ALTSRVR) VALUE('---')
             OVRDBF     FILE(MASJOBLOG)
             DSPJOBLOG  JOB(MAS) OUTPUT(*PRINT)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(ENDCLPGM))

             CRTPF      FILE(QTEMP/MASJOBLOG) RCDLEN(132) SIZE(*NOMAX)
             MONMSG     MSGID(CPF0000) EXEC(CHGPF +
                          FILE(QTEMP/MASJOBLOG) SIZE(*NOMAX))

             CPYSPLF    FILE(QPJOBLOG) TOFILE(QTEMP/MASJOBLOG) +
                          SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)
             DLTSPLF    FILE(QPJOBLOG) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)

             RTVMBRD    FILE(QTEMP/MASJOBLOG) NBRCURRCD(&NBRRCDS)
             IF         COND(&NBRRCDS < 18) THEN(GOTO CMDLBL(ENDCLPGM))

             OVRDBF     FILE(MASLOG) TOFILE(QTEMP/MASJOBLOG) +
                          POSITION(*START) OVRSCOPE(*JOB)
             CALL       PGM(MASACTR) PARM(&ACTLOG)

             IF         COND(&ACTLOG = 'P') THEN(CHGVAR +
                          VAR(&ALTSRVR) VALUE('PND'))

             IF         COND(&ACTLOG = 'Y') THEN(CHGVAR +
                          VAR(&ALTSRVR) VALUE('ALT'))

             IF         COND(&ACTLOG = 'C') THEN(CHGVAR +
                          VAR(&ALTSRVR) VALUE('CFG'))

 ENDCLPGM:   ENDPGM
