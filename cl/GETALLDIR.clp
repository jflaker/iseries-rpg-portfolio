             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : GETALLDIR                         */
         /*                                                          */
         /*   DATE WRITTEN       : |11|08|2001|                      */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : GET DIRECTORY LISTING FROM STORES */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&STR5@) TYPE(*CHAR) LEN(5)
             DCL        VAR(&JOBSTS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBD) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBQ) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBNAM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBN) TYPE(*CHAR) LEN(10)
             DCL        VAR(&RMT) TYPE(*CHAR) LEN(1)
             DCL        VAR(&RMTSYS) TYPE(*CHAR) LEN(8)

             DCLF       FILE(INPIPL)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
 READ:       RCVF       /* INPIPL */
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(ENDCLPGM))

             IF         COND(&INJOBM = 'NEW') THEN(GOTO CMDLBL(READ))

             CHGVAR     VAR(&STR5@) VALUE(&INSTOR)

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
         /*----------------------------------------------------------*/
             GOTO       CMDLBL(READ)

 ENDCLPGM:   RCLRSC

             ENDPGM
