             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : ALTSLSCL                          */
         /*                                                          */
         /*   DATE WRITTEN       : 04/04/2000                        */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : GET ALT SALES    &                */
         /*                         ELECTRONIC JOURNAL FROM STORE    */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&STR5@) TYPE(*CHAR) LEN(5)
             DCL        VAR(&SYS5@) TYPE(*CHAR) LEN(5)
             DCL        VAR(&NT) TYPE(*CHAR) LEN(1)
             DCL        VAR(&PSPROG) TYPE(*CHAR) LEN(10) +
                          VALUE('ALTSALESCL')

             DCLF       FILE(ALTSALESFM)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
             CHGVAR     VAR(&MSGQ) VALUE('ALTSALESCL')

 DISPLAY:    SNDF       RCDFMT(ERRSFLC)
             SNDRCVF    RCDFMT(ALTSLS01)
             RMVMSG     PGMQ(*SAME) CLEAR(*ALL)
             SNDF       RCDFMT(DUMMY)

             IF         COND(&IN03 = '1') THEN(GOTO CMDLBL(ENDCLPGM))
         /*----------------------------------------------------------*/
         /*     VALIDATE FIELDS                                      */
         /*----------------------------------------------------------*/
             IF         COND((&S1STR *LE 100) *OR (&S1SYS *EQ 0)) +
                          THEN(DO)
             SNDPGMMSG  MSG('One or more fields are not valid') +
                          TOPGMQ(*SAME)
             GOTO       CMDLBL(DISPLAY)
             ENDDO

             CHGVAR     VAR(&SYS5@) VALUE(&S1SYS)
             CALL       PGM(GETNTR) PARM(&SYS5@ &NT)
             IF         COND(&NT = 'Y') THEN(DO)
             SNDPGMMSG  MSG('This is an NT store, MORON!') +
                          TOPGMQ(*SAME)
             GOTO       CMDLBL(DISPLAY)
             ENDDO
         /*----------------------------------------------------------*/
         /*     PROCESS                                              */
         /*----------------------------------------------------------*/
             IF         COND(&IN06 = '0') THEN(GOTO CMDLBL(DISPLAY))

             CHGVAR     VAR(&STR5@) VALUE(&S1STR)

             SBMJOB     CMD(CALL PGM(ALTSALESCA) PARM(&STR5@ +
                          &SYS5@)) JOB('ALTS' *CAT &STR5@) +
                          JOBD(LNTJOBD) JOBQ(PRIORITY)
             MONMSG     MSGID(CPF0000)
             SNDPGMMSG  MSG('ALT SALES RETRIEVAL FOR STORE' *BCAT +
                          &STR5@ *BCAT 'WAS SUBMITTED') TOPGMQ(*SAME)
             GOTO       CMDLBL(DISPLAY)

 ENDCLPGM:   RCLRSC

             ENDPGM
