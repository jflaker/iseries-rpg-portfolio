             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : IOPRESET                          */
         /*                                                          */
         /*   DATE WRITTEN       : DEC 19, 1996                      */
         /*   WRITTEN BY         : *REDACTED*                        */
         /*   MODIFIED BY        : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : RESET FSIOP AT STORE (CALLED FROM */
         /*                          NETMENU - SECURED BY PASSWORD   */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&TYPE) TYPE(*CHAR) LEN(1)
             DCL        VAR(&CFGSTS) TYPE(*DEC) LEN(5 0)
             DCL        VAR(&MASERRLMT) TYPE(*DEC) LEN(3)
             DCL        VAR(&$NET) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$NWS) TYPE(*CHAR) LEN(3) VALUE('Res')
             DCL        VAR(&$FSIOP) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$PRT) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$DISK) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$PTF) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$DSKU) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$DIR) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$JOB) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$MARC) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$F1A1) TYPE(*CHAR) LEN(1)
             DCL        VAR(&$POSR) TYPE(*CHAR) LEN(4)

             DCL        VAR(&$FLD5) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FLD6) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FLD7) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FLD8) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FLD9) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FLD0) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$F6A1) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$F6A2) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$F6A3) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$F6A4) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$F6A5) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$SRLNBR) TYPE(*CHAR) LEN(8)

          /* DCL        VAR(&LASTSTS) TYPE(*CHAR) LEN(100) */

             DCL        VAR(&Q) TYPE(*CHAR) LEN(1) VALUE('''')
             DCL        VAR(&STORE) TYPE(*CHAR) LEN(5)
             DCL        VAR(&STRPRF) TYPE(*CHAR) LEN(10)
             DCL        VAR(&PGM) TYPE(*CHAR) LEN(256)
             DCL        VAR(&SIGNON) TYPE(*CHAR) LEN(1)

             DCL        VAR(&IPADR) TYPE(*CHAR) LEN(15)
             DCL        VAR(&QTIME) TYPE(*CHAR) LEN(6)
             DCL        VAR(&QDATE) TYPE(*CHAR) LEN(6)
             DCL        VAR(&NBRRCDS) TYPE(*DEC) LEN(10 0)
             DCL        VAR(&CNT) TYPE(*DEC) LEN(2 0)
             DCL        VAR(&RESULT) TYPE(*DEC) LEN(3 0)
             DCL        VAR(&COUNT) TYPE(*DEC) LEN(1 0)
             DCL        VAR(&JOBSTS) TYPE(*CHAR) LEN(10)

             DCLF       FILE(IOPRESETD)
         /*----------------------------------------------------------*/
         /*        RETRIEVE PROGRAM VARIABLES                        */
         /*----------------------------------------------------------*/
         /*                                                          */
             MONMSG     MSGID(CPF0000)

             RTVNETA    SYSNAME(&SYSNAM)
             RTVJOBA    JOB(&JOB) USER(&USER) TYPE(&TYPE)
             RTVSYSVAL  SYSVAL(QTIME) RTNVAR(&QTIME)
             RTVSYSVAL  SYSVAL(QDATE) RTNVAR(&QDATE)
             CHGVAR     VAR(&SSTIM) VALUE(&QTIME)

             CHGDSPF    FILE(IOPRESETD) DFRWRT(*NO)
         /*----------------------------------------------------------*/
         /* VERIFICATION                                             */
         /*----------------------------------------------------------*/
         /*                                                          */
             IF         COND(%SST(&JOB 1 4) *EQ 'DSP1') THEN(DO)
             SNDRCVF    RCDFMT(WNGTERM)
             GOTO       CMDLBL(ENDCLPGM)
             ENDDO

             IF         COND(%SST(&USER 1 1) *EQ 'F') THEN(DO)
             SNDRCVF    RCDFMT(WNGUSER)
             GOTO       CMDLBL(ENDCLPGM)
             ENDDO

             IF         COND(&TYPE = '1') THEN(DO)
             RTVJOBACT  JOB(RESET_NWS) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *EQ '*ACTIVE' *OR &JOBSTS *EQ +
                          '*JOBQ') THEN(DO)
             CHGVAR     VAR(&IN41) VALUE('1')
             CHGVAR     VAR(&S1STS1) VALUE('RESET OF NETWORK SERVER +
                          ALREADY RUNNING')
             SNDRCVF    RCDFMT(IOPRESET1)
             GOTO       CMDLBL(ENDCLPGM)
             ENDDO

             RTVJOBACT  JOB(RECFGMAS) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *EQ '*ACTIVE' *OR &JOBSTS *EQ +
                          '*JOBQ') THEN(DO)
             CHGVAR     VAR(&IN41) VALUE('1')
             CHGVAR     VAR(&S1STS1) VALUE('RESET OF NETWORK SERVER +
                          ALREADY RUNNING')
             SNDRCVF    RCDFMT(IOPRESET1)
             GOTO       CMDLBL(ENDCLPGM)
             ENDDO

             ENDDO

             RTVJOBACT  JOB(RECFGMAS) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *EQ '*ACTIVE' *OR &JOBSTS *EQ +
                          '*JOBQ') THEN(GOTO CMDLBL(ENDCLPGM))

 VERIFY:     IF         COND(&TYPE = '1') THEN(DO)
             CHGVAR     VAR(&IN50) VALUE('1')
             SNDRCVF    RCDFMT(IOPRESET1)
             IF         COND(&IN03 = '1') THEN(GOTO CMDLBL(ENDCLPGM))
             ENDDO
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
 START:      CRTDTAARA  DTAARA(LNTPROD/IOPRESET) TYPE(*CHAR) LEN(1) +
                          TEXT('Y')
             MONMSG     MSGID(CPF0000) EXEC(CHGDTAARA +
                          DTAARA(LNTPROD/IOPRESET *ALL) VALUE('Y'))
          /*******************************************************/
          /*     DISABLE NETHELP TEMPORARILY SO THEY CANT RUN IT */
          /*******************************************************/
          /* ADDJOBSCDE JOB(DS_NETHELP) CMD(CALL PGM(DS_NETHLP)) + */
          /*              FRQ(*ONCE) JOBD(LNTJOBD) JOBQ(QBASE) +   */
          /*              USER(QSECOFR)                            */

             CHGJOB     OUTQ(QPRINT)
             WRKCFGSTS  CFGTYPE(*NWS) OUTPUT(*PRINT)
             MONMSG     MSGID(CPF0000)

             CHGSPLFA   FILE(QSYSPRT) SPLNBR(*LAST) USRDTA(&SYSNAM)
             MONMSG     MSGID(CPF0000)

             SNDNETSPLF FILE(QSYSPRT) TOUSRID((RXC *COMPANY*)) +
                          SPLNBR(*LAST) PTY(*HIGH)
             MONMSG     MSGID(CPF0000)

             SNDNETMSG  MSG(&SYSNAM *TCAT ' CONFIG STATUS +
                          SENT.               ' *CAT &QTIME *BCAT +
                          &QDATE) TOUSRID((NWSLOG *COMPANY*))
             MONMSG     MSGID(CPF0000)

             SNDNETMSG  MSG(&SYSNAM *TCAT ' SERVER IS +
                          RESETTING.              ' *CAT &QTIME +
                          *BCAT &QDATE) TOUSRID((NWSLOG *COMPANY*))
             CHGVAR     VAR(&STORE) VALUE(%SST(&SYSNAM 4 5))
             CHGVAR     VAR(&IN50) VALUE('0')
         /*----------------------------------------------------------*/
         /*  SEND "RES" - RESET STATUS TO *COMPANY*                     */
         /*----------------------------------------------------------*/
             CRTDTAARA  DTAARA(LNTPROD/LASTSTS) TYPE(*CHAR)
             MONMSG     MSGID(CPF0000)

             CHGDTAARA  DTAARA(LASTSTS) VALUE(&$NET    *CAT +
                                              &$NWS    *CAT +
                                              &$FSIOP  *CAT +
                                              &$PRT    *CAT +
                                              &$PTF    *CAT +
                                              &$DISK   *CAT +
                                              &$DSKU   *CAT +
                                              &$DIR    *CAT +
                                              &$JOB    *CAT +
                                              &$MARC   *CAT +
                                              &$F1A1   *CAT +
                                              &$POSR   *CAT +
                                              &$FLD5   *CAT +
                                              &$FLD6   *CAT +
                                              &$FLD7   *CAT +
                                              &$FLD8   *CAT +
                                              &$FLD9   *CAT +
                                              &$FLD0   *CAT +
                                              &$F6A1   *CAT +
                                              &$F6A2   *CAT +
                                              &$F6A3   *CAT +
                                              &$F6A4   *CAT +
                                              &$F6A5   *CAT +
                                              &$SRLNBR)
         /*----------------------------------------------------------*/
 SEND:       CHGVAR     VAR(&PGM) VALUE('CALL RCVSTSCL PARM(' *CAT +
                                &Q *CAT &STORE   *CAT &Q *BCAT +
                                &Q *CAT &$NET    *CAT &Q *BCAT +
                                &Q *CAT &$NWS    *CAT &Q *BCAT +
                                &Q *CAT &$FSIOP  *CAT &Q *BCAT +
                                &Q *CAT &$PRT    *CAT &Q *BCAT +
                                &Q *CAT &$PTF    *CAT &Q *BCAT +
                                &Q *CAT &$DISK   *CAT &Q *BCAT +
                                &Q *CAT &$DSKU   *CAT &Q *BCAT +
                                &Q *CAT &$DIR    *CAT &Q *BCAT +
                                &Q *CAT &$JOB    *CAT &Q *BCAT +
                                &Q *CAT &$MARC   *CAT &Q *BCAT +
                                &Q *CAT &$F1A1   *CAT &Q *BCAT +
                                &Q *CAT &$POSR   *CAT &Q *BCAT +
                                &Q *CAT &$FLD5   *CAT &Q *BCAT +
                                &Q *CAT &$FLD6   *CAT &Q *BCAT +
                                &Q *CAT &$FLD7   *CAT &Q *BCAT +
                                &Q *CAT &$FLD8   *CAT &Q *BCAT +
                                &Q *CAT &$FLD9   *CAT &Q *BCAT +
                                &Q *CAT &$FLD0   *CAT &Q *BCAT +
                                &Q *CAT &$F6A1   *CAT &Q *BCAT +
                                &Q *CAT &$F6A2   *CAT &Q *BCAT +
                                &Q *CAT &$F6A3   *CAT &Q *BCAT +
                                &Q *CAT &$F6A4   *CAT &Q *BCAT +
                                &Q *CAT &$F6A5   *CAT &Q *BCAT +
                                &Q *CAT &$SRLNBR *CAT &Q *CAT ')')

             SBMRMTCMD  CMD(&PGM) DDMFILE(*COMPANY*)
             MONMSG     MSGID(CPF0000)

             RCLRSC
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/
 END_AUTO:   IF         COND(&TYPE = '1') THEN(DO)
             OVRPRTF    FILE(QPDSPSTS) OUTQ(QPRINT)
             WRKSYSSTS  OUTPUT(*PRINT)

             CHGVAR     VAR(&IN41) VALUE('1')
             CHGVAR     VAR(&S1STS1) VALUE('Ending Subsystem AUTOSBS')
             SNDF       RCDFMT(IOPRESET1)
             ENDDO

             ENDSBS     SBS(AUTOSBS) OPTION(*IMMED)
             MONMSG     MSGID(CPF0000)
             DLYJOB     DLY(2)
         /*----------------------------------------------------------*/
         /*  END TCP/IP                                              */
         /*----------------------------------------------------------*/
 END_TCP:    CHGVAR     VAR(&IN42) VALUE('0')
             CHGVAR     VAR(&IN43) VALUE('0')
             CHGVAR     VAR(&IN44) VALUE('0')
             CHGVAR     VAR(&IN45) VALUE('0')

             CHGVAR     VAR(&S1STS2) VALUE(' ')
             CHGVAR     VAR(&S1STS3) VALUE(' ')
             CHGVAR     VAR(&S1STS4) VALUE(' ')
             CHGVAR     VAR(&S1STS5) VALUE(' ')

             IF         COND(&TYPE = '1') THEN(DO)
             CHGVAR     VAR(&IN41) VALUE('0')
             CHGVAR     VAR(&IN42) VALUE('1')
             CHGVAR     VAR(&S1STS2) VALUE('Ending TCP/IP')
             SNDF       RCDFMT(IOPRESET1)
             ENDDO

             CALL       PGM(GETIPR) PARM(&STORE '400' &IPADR)
             ENDTCPIFC  INTNETADR(&IPADR)
             MONMSG     MSGID(CPF0000)
             ENDTCPIFC  INTNETADR('*REDACTED* ')
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/
         /*  SEND MESSAGE TO STORE DEVICE, ACQUIRE AND SHOW STATUS   */
         /*----------------------------------------------------------*/
             IF         COND(&JOB *NE 'DSP01') THEN(DO)
             CHGVAR     VAR(&SIGNON) VALUE('N')
             CALL       PGM(CHKUSRJOB) PARM(&JOB &STRPRF &SIGNON)

             IF         COND(&SIGNON = 'Y') THEN(DO)
             SNDMSG     MSG('CALL STRNWSFAIL') TOMSGQ(DSP01)
             MONMSG     MSGID(CPF0000)
             ENDDO
             ENDDO
         /*----------------------------------------------------------*/
         /*  VARY OFF MASTER SERVER (MAS)                            */
         /*----------------------------------------------------------*/
 V_OFF_MAS:  IF         COND(&TYPE = '1') THEN(DO)
             CHGVAR     VAR(&IN42) VALUE('0')
             CHGVAR     VAR(&IN43) VALUE('1')
             CHGVAR     VAR(&S1STS3) VALUE('Varying OFF Master Server')
             SNDF       RCDFMT(IOPRESET1)
             ENDDO

             VRYCFG     CFGOBJ(MAS) CFGTYPE(*NWS) STATUS(*OFF)
             MONMSG     MSGID(CPF0000)

 CHECK_OFF:  RTVCFGSTS  CFGD(MAS) CFGTYPE(*NWS) STSCDE(&CFGSTS)
             IF         COND(&CFGSTS *NE 0) THEN(DO)
             DLYJOB     DLY(10)
             GOTO       CMDLBL(CHECK_OFF)
             ENDDO
         /*----------------------------------------------------------*/
         /*  VARY ON MASTER SERVER (MAS)                             */
         /*----------------------------------------------------------*/
 V_ON_MAS:   IF         COND(&TYPE = '1') THEN(DO)
             CHGVAR     VAR(&IN43) VALUE('0')
             CHGVAR     VAR(&IN44) VALUE('1')
             CHGVAR     VAR(&S1STS4) VALUE('Varying ON Master Server')
             SNDF       RCDFMT(IOPRESET1)
             ENDDO

             VRYCFG     CFGOBJ(MAS) CFGTYPE(*NWS) STATUS(*ON)
             MONMSG     MSGID(CPF0000)

             DLYJOB     DLY(10)
         /*----------------------------------------------------------*/
         /*  RESTART SUBSYSTEM AUTOSBS                               */
         /*----------------------------------------------------------*/
 STR_AUTO:   IF         COND(&TYPE = '1') THEN(DO)
             CHGVAR     VAR(&IN44) VALUE('0')
             CHGVAR     VAR(&IN45) VALUE('1')
             CHGVAR     VAR(&S1STS5) VALUE('Starting SubSystem +
                          AUTOSBS')
             SNDF       RCDFMT(IOPRESET1)
             ENDDO

             STRSBS     SBSD(AUTOSBS)
             MONMSG     MSGID(CPF0000)

             DLYJOB     DLY(10)

         /*----------------------------------------------------------*/
         /*  CHECK FOR MAS TO BE ACTIVE - ONLY IF STORE PROFILE IS   */
         /*     RUNNING RESET                                        */
         /*----------------------------------------------------------*/

 MAS:        CHGVAR     VAR(&SPROC) VALUE('Waiting for Master Server +
                          to activate')
             CHGVAR     VAR(&CNT) VALUE(0)

 CHKMAS:     SNDF       RCDFMT(RESET)

             RTVJOBACT  JOB(MAS) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(GOTO CMDLBL(ENDCLPGM))

             DSPJOBLOG  JOB(MAS) OUTPUT(*PRINT)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(PROB))

             CRTPF      FILE(QTEMP/MASJOBLOG) RCDLEN(132)
             CPYSPLF    FILE(QPJOBLOG) TOFILE(QTEMP/MASJOBLOG) +
                          SPLNBR(*LAST)
             DLTSPLF    FILE(QPJOBLOG) SPLNBR(*LAST)

             RTVMBRD    FILE(QTEMP/MASJOBLOG) NBRCURRCD(&NBRRCDS)

 MASERRLMT:  RTVDTAARA  DTAARA(LNTPROD/MASERRLMT) RTNVAR(&MASERRLMT)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             CRTDTAARA  DTAARA(LNTPROD/MASERRLMT) TYPE(*DEC) LEN(3) +
                          VALUE(085)
             GOTO       CMDLBL(MASERRLMT)
             ENDDO

             IF         COND(&NBRRCDS > &MASERRLMT) THEN(GOTO +
                          CMDLBL(PROB))

             CALL       PGM(MASACTCL) PARM(&RESULT)
             IF         COND(&RESULT *GT 0) THEN(GOTO +
                          CMDLBL(DSPDIRECTN))

             CHGVAR     VAR(&CNT) VALUE(&CNT + 1)

             IF         COND(&CNT = 90) THEN(GOTO CMDLBL(PROB))

             DLYJOB     DLY(10)

 CHECK_FAIL: RTVCFGSTS  CFGD(MAS) CFGTYPE(*NWS) STSCDE(&CFGSTS)
             IF         COND(&CFGSTS *GE 80) THEN(DO)
             SNDNETMSG  MSG(&SYSNAM *TCAT ' FAILED IN +
                          RESET.                  ' *CAT &QTIME +
                          *BCAT &QDATE) TOUSRID((NWSLOG *COMPANY*))

             CHGVAR     VAR(&COUNT) VALUE(&COUNT + 1)
             IF         COND(&COUNT > 1) THEN(GOTO CMDLBL(PROB))

             GOTO       CMDLBL(START)
             ENDDO

             GOTO       CMDLBL(CHKMAS)
         /*----------------------------------------------------------*/

 PROB:       SNDRCVF    RCDFMT(PROB)
             GOTO       CMDLBL(ENDCLPGM)

 DSPDIRECTN: SNDRCVF    RCDFMT(DIRECTN)

             OVRPRTF    FILE(QPDSPSTS) OUTQ(QPRINT)
             WRKSYSSTS  OUTPUT(*PRINT)

 ENDCLPGM:   CHGDTAARA  DTAARA(LNTPROD/IOPRESET *ALL) VALUE(' ')

          /* ADDJOBSCDE JOB(EN_NETHELP) CMD(CALL PGM(EN_NETHLP)) + */
          /*              FRQ(*ONCE) JOBD(LNTJOBD) JOBQ(QBASE) +   */
          /*              USER(QSECOFR)                            */

             IF         COND(&TYPE = '1') THEN(SIGNOFF)
             ENDPGM
