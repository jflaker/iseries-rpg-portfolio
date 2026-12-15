             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : GETDIRCL                          */
         /*                                                          */
         /*   DATE WRITTEN       : |11|08|2001|                      */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : GET DIRECTORY LISTING FROM STORES */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&MSGQ) TYPE(*CHAR) LEN(10)
             DCL        VAR(&STR5@) TYPE(*CHAR) LEN(5)
             DCL        VAR(&STR4@) TYPE(*CHAR) LEN(4)
             DCL        VAR(&STR4#) TYPE(*DEC) LEN(4 0)
             DCL        VAR(&JOBSTS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBD) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBQ) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBNAM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBN) TYPE(*CHAR) LEN(10)
             DCL        VAR(&RMT) TYPE(*CHAR) LEN(1)
             DCL        VAR(&RMTSYS) TYPE(*CHAR) LEN(8)

             DCL        VAR(&VALID) TYPE(*CHAR) LEN(1)
             DCLF       FILE(GETDIRD)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
             CHGVAR     VAR(&MSGQ) VALUE('GETDIRCL')

 DISPLAY:    SNDF       RCDFMT(ERRSFLC)
             SNDRCVF    RCDFMT(GETDIR01) /* Get date */
             RMVMSG     PGMQ(*SAME) CLEAR(*ALL)
             SNDF       RCDFMT(DUMMY)

             IF         COND(&IN03 = '1') THEN(GOTO CMDLBL(ENDCLPGM))

             IF         COND(&S1STR5 *NE 0 *AND &S1ALL = 'X') THEN(DO)
             SNDPGMMSG  MSG('Store Number selection and All Stores +
                          are mutually exclusive') TOPGMQ(*SAME)
             GOTO       CMDLBL(DISPLAY)
             ENDDO

             IF         COND(&S1STR5 *NE 0) THEN(DO)
             CHGVAR     VAR(&STR5@) VALUE(&S1STR5)
             CHGVAR     VAR(&STR4#) VALUE(&STR5@)
             CALL       PGM(CHKSTR#) PARM(&STR4# &VALID)
             IF         COND(&VALID *NE 'Y') THEN(DO)
             SNDPGMMSG  MSG('Please Specify a valid Store Number') +
                          TOPGMQ(*SAME)
             GOTO       CMDLBL(DISPLAY)
             ENDDO
             ENDDO

             IF         COND(&IN06 = '0') THEN(GOTO CMDLBL(DISPLAY))
         /*----------------------------------------------------------*/
             IF         COND(&S1STR5 *NE 0) THEN(DO)
             CHGVAR     VAR(&STR5@) VALUE(&S1STR5)

             CHGVAR     VAR(&JOBNAM) VALUE('DIR_' *TCAT &STR5@)
             RTVJOBACT  JOB(&JOBNAM) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *EQ '*ACTIVE' *OR &JOBSTS *EQ +
                          '*JOBQ') THEN(GOTO CMDLBL(ENDCLPGM))

             CHGVAR     VAR(&JOBN) VALUE('DIR')
             CALL       PGM(GETQJ) PARM(' ' &JOBD &JOBQ &JOBN &RMT +
                          &RMTSYS)
             SBMJOB     CMD(CALL PGM(SS0721CL) PARM(&STR5@)) +
                          JOB('DIR_' *TCAT &STR5@) JOBD(LNTJOBD) +
                          JOBQ(&JOBQ)
             MONMSG     MSGID(CPF0000)
             DLYJOB     DLY(2)
             SNDPGMMSG  MSG('Retrieve Directory Listing for store' +
                          *CAT &STR5@ *CAT 'Submitted') TOPGMQ(*SAME)
             ENDDO
         /*----------------------------------------------------------*/
             IF         COND(&S1ALL = 'X') THEN(DO)
             CALL       PGM(GETALLDIR)
             SNDPGMMSG  MSG('Retrieve Directory Listing for All +
                          stores has been submitted') TOPGMQ(*SAME)
             ENDDO
         /*----------------------------------------------------------*/
             GOTO       CMDLBL(DISPLAY)

 ENDCLPGM:   RCLRSC

             ENDPGM
