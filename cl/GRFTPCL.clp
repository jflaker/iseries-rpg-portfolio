             PGM        PARM(&STORE)
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : GRSTROUT                          */
         /*                                                          */
         /*   DATE WRITTEN       : 01/24/2000                        */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   :                                   */
         /*                                                          */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&STORE) TYPE(*CHAR) LEN(5)
             DCL        VAR(&GRFILE) TYPE(*CHAR) LEN(10)
             DCL        VAR(&OK) TYPE(*CHAR) LEN(1)
             DCLF       FILE(QAFDMBRL)

         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
             MONMSG     MSGID(CPF0000)
             CHGVAR     VAR(&GRFILE) VALUE('GRS' *TCAT &STORE *TCAT +
                          'PF')
             DSPFD      FILE(&GRFILE) TYPE(*MBRLIST) +
                          OUTPUT(*OUTFILE) OUTFILE(QTEMP/GRFILEMBRL)

             OVRDBF     FILE(QAFDMBRL) TOFILE(QTEMP/GRFILEMBRL)
READ:        RCVF
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(END))
             CALL       PGM(GRFTPOUTCL) PARM(&STORE &MLNAME &OK)

             IF         COND(&OK = 'Y') THEN(DO)
RESUME:      RMVM       FILE(&GRFILE) MBR(&MLNAME)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             DLYJOB     DLY(30)
             GOTO       CMDLBL(RESUME)
             ENDDO
             ENDDO
             GOTO       CMDLBL(READ)

         /*----------------------------------------------------------*/

 END:        ENDPGM
