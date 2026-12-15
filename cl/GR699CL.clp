             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : GRSTROUT                          */
         /*                                                          */
         /*   DATE WRITTEN       : 01/24/2000                        */
         /*   DATE MODIFIED      : 01/24/2000                        */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : DELETE MARCOLE PROCESS FILES      */
         /*                                                          */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCLF       FILE(GRDON)
             DCL        VAR(&LINK) TYPE(*CHAR) LEN(50)
             DCL        VAR(&RECORDS) TYPE(*DEC) LEN(10 0)
             DCL        VAR(&DIRSTS) TYPE(*CHAR) LEN(3)
             DCL        VAR(&SYSNAM) TYPE(*CHAR) LEN(8)
             DCL        VAR(&DLTNAME) TYPE(*CHAR) LEN(50)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/


             MONMSG     MSGID(CPF0000)
             RTVNETA    SYSNAME(&SYSNAM)
             /************************************************/

             RTVDTAARA  DTAARA(DIRSTS) RTNVAR(&DIRSTS)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(ENDCLPGM))

             IF         COND(&DIRSTS = 'DWN') THEN(GOTO +
                          CMDLBL(ENDCLPGM))

             /************************************************/
             /* RUN A FULL DELETE ON LNT00699 ONLY                */
             /************************************************/
             IF         COND(&SYSNAM = 'LNT00699') THEN(DO)

             CHGVAR     VAR(&LINK) +
                          VALUE('/QLANSRV/APPDRIVE/MARCRECV/*')
             RMVLNK     OBJLNK(&LINK)
             MONMSG     MSGID(CPF0000)
             GOTO       CMDLBL(ENDCLPGM)
             ENDDO

         /************************************************************/
         /* CREATE A LIST OF FILES TO DELETE                         */
         /************************************************************/
             OVRPRTF    FILE(QSYSPRT) OUTQ(QPRINT)
             CRTPF      FILE(QTEMP/GRDON) RCDLEN(80)
             OVRDBF     FILE(GRDON) TOFILE(QTEMP/GRDON)
             DSPLNK     OBJ('/QLANSRV/APPDRIVE/MARCRECV/*.DON') +
                          OUTPUT(*PRINT) DETAIL(*BASIC)
             MONMSG     MSGID(CPF0000)
             CPYSPLF    FILE(QSYSPRT) TOFILE(QTEMP/GRDON) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)
             DLTSPLF    FILE(QSYSPRT) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)

             DSPLNK     OBJ('/QLANSRV/APPDRIVE/MARCRECV/*.ZIP') +
                          OUTPUT(*PRINT) DETAIL(*BASIC)
             MONMSG     MSGID(CPF0000)
             CPYSPLF    FILE(QSYSPRT) TOFILE(QTEMP/GRDON) +
                          SPLNBR(*LAST) MBROPT(*ADD)
             MONMSG     MSGID(CPF0000)
             DLTSPLF    FILE(QSYSPRT) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)

             /********************************************************/
             /*  TEST FILE TO SEE IF WE SHOULD PROCEED WITH DELETION */
             /*    OF FILES FROM LIST                                */
             /********************************************************/
             RTVMBRD    FILE(QTEMP/GRDON) NBRCURRCD(&RECORDS)
             MONMSG     MSGID(CPF0000)

             IF         COND(&RECORDS > 8) THEN(DO)
 READ:       RCVF
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(ENDCLPGM))

             CHGVAR     VAR(&LINK) VALUE(%SST(&GRDON 2 13))
             CHGVAR     VAR(&DLTNAME) +
                          VALUE('/QLANSRV/APPDRIVE/MARCRECV/' *TCAT +
                          &LINK)

             RMVLNK     OBJLNK(&DLTNAME)
             MONMSG     MSGID(CPF0000)

             GOTO       CMDLBL(READ)
             ENDDO

 ENDCLPGM:   ENDPGM
