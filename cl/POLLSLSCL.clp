             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : POLLSLSCL                         */
         /*                                                          */
         /*   DATE WRITTEN       : 11/27/2001                        */
         /*   WRITTEN BY         : J.FLAKER                          */
         /*   PROGRAM FUNCTION   : SEND % OF STORE SALES RETRIEVED   */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&TIMENOW) TYPE(*CHAR) LEN(6)

             DCL        VAR(&PCT) TYPE(*DEC) LEN(3 0)
             DCL        VAR(&SLSCNL) TYPE(*DEC) LEN(4 0)
             DCL        VAR(&PCT@) TYPE(*CHAR) LEN(3)
             DCL        VAR(&DOCD) TYPE(*CHAR) LEN(44)
             DCL        VAR(&MSG) TYPE(*CHAR) LEN(500)
             DCL        VAR(&PGMERR) TYPE(*CHAR) LEN(10)
             DCL        VAR(&DSTD) TYPE(*CHAR) LEN(40)

             DCL        VAR(&JOBN) TYPE(*CHAR) LEN(10)
             DCL        VAR(&STRT) TYPE(*CHAR) LEN(6)
             DCL        VAR(&ENDT) TYPE(*CHAR) LEN(6)
             DCL        VAR(&PGMNM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBD) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBQ) TYPE(*CHAR) LEN(10)
             DCL        VAR(&USER) TYPE(*CHAR) LEN(10)
             DCL        VAR(&GET) TYPE(*CHAR) LEN(1)

             DCL        VAR(&HOUR) TYPE(*CHAR) LEN(2)
             DCL        VAR(&MINUTE) TYPE(*CHAR) LEN(2)
             DCL        VAR(&FLAG) TYPE(*CHAR) LEN(1)
             DCL        VAR(&DELAY) TYPE(*DEC) LEN(2 0)
             DCL        VAR(&HOURD) TYPE(*DEC) LEN(2 0)
             DCL        VAR(&RESUME) TYPE(*CHAR) LEN(6)
         /*----------------------------------------------------------*/
         /*        RETRIEVE PROGRAM VARIABLES                        */
         /*----------------------------------------------------------*/
         /*                                                          */
 START:      RTVSYSVAL  SYSVAL(QTIME) RTNVAR(&TIMENOW)

             RTVDTAARA  DTAARA(POLLDLY) RTNVAR(&DELAY)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             CRTDTAARA  DTAARA(LNTPROD/POLLDLY) TYPE(*DEC) LEN(2 0) +
                          VALUE(30)
             MONMSG     MSGID(CPF0000) EXEC(CHGVAR VAR(&DELAY) +
                          VALUE(30))
             ENDDO
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             CHGVAR     VAR(&JOBN) VALUE('POLL_SALES')

             CALL       PGM(GETJOBTMR) PARM(&JOBN &STRT &ENDT &PGMNM +
                          &JOBD &JOBQ &USER &GET)

             IF         COND(&ENDT *NE '000000' *AND &ENDT *NE ' ') +
                          THEN(IF COND((&TIMENOW > &ENDT) *AND +
                          (&TIMENOW < &STRT)) THEN(GOTO +
                          CMDLBL(ENDJOB)))

             CALL       PGM(POLLENDR) PARM(&PCT &SLSCNL) /* check +
                          for percent of sales received */

             CHGVAR     VAR(&PCT@) VALUE(&PCT)
             CHGVAR     VAR(&PGMERR) VALUE('SALES RCVD')
             CHGVAR     VAR(&DSTD) VALUE('SALES MSG')
             CHGVAR     VAR(&DOCD) VALUE('SALES RCVD')
             CHGVAR     VAR(&MSG) VALUE(&PCT@ *TCAT '% of stores +
                          sales received at' *BCAT &TIMENOW)
             CALL       PGM(DSTMSGR) PARM(&PGMERR &DSTD &MSG &DOCD)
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

 ENDJOB:     ENDPGM
