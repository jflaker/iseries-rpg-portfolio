             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION :  POLLSPAWNC                       */
         /*                                                          */
         /*   DATE WRITTEN       :  |10|12|2000|                     */
         /*   WRITTEN BY         :  JEFF FLAKER                      */
         /*   PROGRAM FUNCTION   :  SPAWN POLLING PROGRAMS           */
         /*   INTERFACE SECTION  :                                   */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/

             DCL        VAR(&HOUR) TYPE(*CHAR) LEN(2)
             DCL        VAR(&MINUTE) TYPE(*CHAR) LEN(2)
             DCL        VAR(&FLAG) TYPE(*CHAR) LEN(1)
             DCL        VAR(&DELAY) TYPE(*DEC) LEN(2 0)
             DCL        VAR(&HOURD) TYPE(*DEC) LEN(2 0)
             DCL        VAR(&RESUME) TYPE(*CHAR) LEN(6)

         /*----------------------------------------------------------*/
         /*        RETRIEVE PROGRAM VARIABLES                        */
         /*----------------------------------------------------------*/

 START:      RTVDTAARA  DTAARA(POLLDLY) RTNVAR(&DELAY)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             CRTDTAARA  DTAARA(LNTPROD/POLLDLY) TYPE(*DEC) LEN(2 0) +
                          VALUE(15)
             MONMSG     MSGID(CPF0000) EXEC(CHGVAR VAR(&DELAY) +
                          VALUE(15))
             ENDDO

             CHGVAR     VAR(&FLAG) VALUE('Y')

             RTVSYSVAL  SYSVAL(QMINUTE) RTNVAR(&MINUTE)
             IF         COND((&MINUTE = '15') *OR (&MINUTE = '45')) +
                          THEN(CHGVAR VAR(&FLAG) VALUE('N'))

             IF         COND(&MINUTE = '00') THEN(CHGVAR VAR(&FLAG) +
                          VALUE('H'))
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/

             IF         COND(&FLAG = 'H') THEN(CALL PGM(POLLSLSCL))

         /*  CALL       PGM(POLLMONR) PARM(&FLAG)   */

         /*----------------------------------------------------------*/

 SETDLY:     RTVSYSVAL  SYSVAL(QHOUR) RTNVAR(&HOUR)
             CHGVAR     VAR(&HOURD) VALUE(&HOUR)
             RTVSYSVAL  SYSVAL(QMINUTE) RTNVAR(&MINUTE)

             IF         COND(&DELAY *EQ 15) THEN(DO)
             IF         COND(&MINUTE *LT '15') THEN(GOTO CMDLBL(DLY15))
             IF         COND(&MINUTE *LT '30') THEN(GOTO CMDLBL(DLY30))
             IF         COND(&MINUTE *LT '45') THEN(GOTO CMDLBL(DLY45))

             CHGVAR     VAR(&HOURD) VALUE(&HOURD + 1)
             IF         COND(&HOURD = 24) THEN(CHGVAR VAR(&HOURD) +
                          VALUE(00))
             CHGVAR     VAR(&HOUR) VALUE(&HOURD)
             CHGVAR     VAR(&RESUME) VALUE(&HOUR *CAT '0000')
             GOTO       CMDLBL(DELAY)
             ENDDO

             IF         COND(&DELAY *EQ 30) THEN(DO)
             IF         COND(&MINUTE *LT '30') THEN(GOTO CMDLBL(DLY30))

             CHGVAR     VAR(&HOURD) VALUE(&HOURD + 1)
             IF         COND(&HOURD = 24) THEN(CHGVAR VAR(&HOURD) +
                          VALUE(00))
             CHGVAR     VAR(&HOUR) VALUE(&HOURD)
             CHGVAR     VAR(&RESUME) VALUE(&HOUR *CAT '0000')
             GOTO       CMDLBL(DELAY)
             ENDDO

 /* &DELAY NOT = TO 15 OR 30 SO ASSUME ITS HOURLY     */

             CHGVAR     VAR(&HOURD) VALUE(&HOURD + 1)
             IF         COND(&HOURD = 24) THEN(CHGVAR VAR(&HOURD) +
                          VALUE(00))
             CHGVAR     VAR(&HOUR) VALUE(&HOURD)
             CHGVAR     VAR(&RESUME) VALUE(&HOUR *CAT '0000')
             GOTO       CMDLBL(DELAY)

 DLY15:      CHGVAR     VAR(&RESUME) VALUE(&HOUR *CAT '1500')
             GOTO       CMDLBL(DELAY)

 DLY30:      CHGVAR     VAR(&RESUME) VALUE(&HOUR *CAT '3000')
             GOTO       CMDLBL(DELAY)

 DLY45:      CHGVAR     VAR(&RESUME) VALUE(&HOUR *CAT '4500')

 DELAY:      DLYJOB     RSMTIME(&RESUME)
             GOTO       CMDLBL(START)

 ENDCLPGM:   ENDPGM
