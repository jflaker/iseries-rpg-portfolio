             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : CHKNSMGRCL                        */
         /*                                                          */
         /*   DATE WRITTEN       : 07/14/2004                        */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : CHECK FOR NECESSARY JOBS FOR NSM  */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
             DCL        VAR(&QYTSTS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&HTTPSTS) TYPE(*CHAR) LEN(10)

             DCL        VAR(&PGMERR) TYPE(*CHAR) LEN(10) +
                          VALUE('NWSMGR')
             DCL        VAR(&DSTD) TYPE(*CHAR) LEN(40) VALUE('NWSMGR')
             DCL        VAR(&MSG) TYPE(*CHAR) LEN(500)
             DCL        VAR(&DOCD) TYPE(*CHAR) LEN(44)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
             MONMSG     MSGID(CPF0000)

             RTVJOBACT  JOB(QYTCNSLD) STATUS(&QYTSTS)
             RTVJOBACT  JOB(NSMGR) STATUS(&HTTPSTS)

             IF         COND(&QYTSTS *EQ '*ACTIVE') THEN(GOTO +
                          CMDLBL(ENDCLPGM))
         /*----------------------------------------------------------*/
             IF         COND(&HTTPSTS *EQ '*ACTIVE') THEN(DO)
             ENDTCPSVR  SERVER(*HTTP) HTTPSVR(NSMGR)
             DLYJOB     DLY(10)

LOOP:        RTVJOBACT  JOB(NSMGR) STATUS(&HTTPSTS)
             IF         COND(&HTTPSTS *EQ '*ACTIVE') THEN(DO)
             DLYJOB     DLY(5)
             GOTO       CMDLBL(LOOP)
             ENDDO

             ENDDO
         /*----------------------------------------------------------*/
             CHGVAR     VAR(&DOCD) VALUE('Server NWSMGR starting')
             CHGVAR     VAR(&MSG) VALUE('Server NWSMGR starting')
             CALL       PGM(DSTMSGR) PARM(&PGMERR &DSTD &MSG &DOCD)

             STRTCPSVR  SERVER(*HTTP) HTTPSVR(NSMGR)

LOOP2:       RTVJOBACT  JOB(NSMGR) STATUS(&HTTPSTS)
             IF         COND(&HTTPSTS *NE '*ACTIVE') THEN(DO)
             DLYJOB     DLY(5)
             GOTO       CMDLBL(LOOP2)
             ENDDO

             CHGVAR     VAR(&DOCD) VALUE('Log in Daemon starting')
             CHGVAR     VAR(&MSG) VALUE('Log in Daemon starting')
             CALL       PGM(DSTMSGR) PARM(&PGMERR &DSTD &MSG &DOCD)

             CALL       PGM(QYTCV2/QYTCUSVR) PARM('STRTCPSVR ')
         /*----------------------------------------------------------*/
 ENDCLPGM:   ENDPGM
