             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : POLLMONC                          */
         /*                                                          */
         /*   DATE WRITTEN       : |10|12|2000|                      */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   :                                   */
         /*   INTERFACE SECTION  :                                   */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
             DCL        VAR(&HOUR#) TYPE(*DEC) LEN(2 0)
             DCL        VAR(&JOBSTS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBSTS1) TYPE(*CHAR) LEN(10)
             DCL        VAR(&HOUR) TYPE(*CHAR) LEN(2)
             DCL        VAR(&MINUTE#) TYPE(*DEC) LEN(2 0)
             DCL        VAR(&MINUTE) TYPE(*CHAR) LEN(2)
             DCL        VAR(&TIME) TYPE(*CHAR) LEN(6)

             DCL        VAR(&PARM) TYPE(*CHAR) LEN(10) +
                          VALUE('GOTSALES')
             DCL        VAR(&STRT@) TYPE(*CHAR) LEN(6)
             DCL        VAR(&ENDT@) TYPE(*CHAR) LEN(6)
             DCL        VAR(&PGMNM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBD) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBQ) TYPE(*CHAR) LEN(10)
             DCL        VAR(&USER) TYPE(*CHAR) LEN(10)
             DCL        VAR(&GET) TYPE(*CHAR) LEN(1)

             DCL        VAR(&RMT) TYPE(*CHAR) LEN(1)
             DCL        VAR(&RMTSYS) TYPE(*CHAR) LEN(8)

             DCL        VAR(&GOTSLS) TYPE(*CHAR) LEN(1)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
 START:      RTVSYSVAL  SYSVAL(QHOUR) RTNVAR(&HOUR)
             RTVSYSVAL  SYSVAL(QMINUTE) RTNVAR(&MINUTE)

             CHGVAR     VAR(&HOUR#) VALUE(&HOUR)
             CHGVAR     VAR(&MINUTE#) VALUE(&MINUTE)
             CHGVAR     VAR(&GOTSLS) VALUE(' ')

             IF         COND(&HOUR# <= 13) THEN(CALL PGM(GOTSALESR) +
                          PARM(&GOTSLS))

             IF         COND(&HOUR# = 14) THEN(DO)
             CHGJOB     SWS(1XXXXXXX)
             CALL       PGM(GOTSALESR) PARM(&GOTSLS)
             ENDDO
         /*----------------------------------------------------------*/
 GOTSLS:     CALL       PGM(GETJOBTMR) PARM(&PARM &STRT@ &ENDT@ +
                          &PGMNM &JOBD &JOBQ &USER &GET)

             IF         COND(&MINUTE# > 30) THEN(CHGVAR VAR(&HOUR#) +
                          VALUE(&HOUR# + 2))
             ELSE       CMD(CHGVAR VAR(&HOUR#) VALUE(&HOUR# + 1))

             CHGVAR     VAR(&HOUR) VALUE(&HOUR#)

             CHGVAR     VAR(&TIME) VALUE(&HOUR *CAT '0000')
         /*----------------------------------------------------------*/
             IF         COND(&TIME > &ENDT@ *OR &GOTSLS = ' ') +
                          THEN(GOTO CMDLBL(ENDCLPGM))

             DLYJOB     RSMTIME(&TIME)
             GOTO       CMDLBL(START)
         /*----------------------------------------------------------*/
 ENDCLPGM:   ENDPGM
