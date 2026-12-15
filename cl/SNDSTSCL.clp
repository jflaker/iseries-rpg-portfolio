             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : SNDSTSCL                          */
         /*                                                          */
         /*   DATE WRITTEN       : NOV. 12, 1996                     */
         /*   WRITTEN BY         : *REDACTED*                        */
         /*   MODIFIED BY        : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : SEND STATUS' FROM STORE TO *COMPANY* */
         /*----------------------------------------------------------*/
         /*        M O D I F I C A T I O N S                         */
         /*----------------------------------------------------------*/
         /* 04/19/2000  MXG  10269  CHECK IF MAS IS ACTIVE AND FIX   */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&SMON) TYPE(*CHAR) LEN(7)
             DCL        VAR(&SMONDLY) TYPE(*CHAR) LEN(8)
             DCL        VAR(&SMONSTS) TYPE(*CHAR) LEN(16)

             DCL        VAR(&SASCSTS) TYPE(*CHAR) LEN(15)
             DCL        VAR(&SFSIOPSTS) TYPE(*CHAR) LEN(15)

             DCL        VAR(&SRTRADR) TYPE(*CHAR) LEN(15)
             DCL        VAR(&SRTRSTS) TYPE(*CHAR) LEN(15)

             DCL        VAR(&SNWSSTS) TYPE(*CHAR) LEN(15)

             DCL        VAR(&SPRTSTS) TYPE(*CHAR) LEN(16)
             DCL        VAR(&SPRTDEV) TYPE(*CHAR) LEN(18)

             DCL        VAR(&CFGSTS) TYPE(*DEC) LEN(5 0)

             DCL        VAR(&SYSNAM) TYPE(*CHAR) LEN(8)
             DCL        VAR(&QTIME) TYPE(*CHAR) LEN(6)

             DCL        VAR(&JOBNAM) TYPE(*CHAR) LEN(10) +
                          VALUE('STR_STS')
             DCL        VAR(&STRTIM) TYPE(*CHAR) LEN(6)
             DCL        VAR(&ENDTIM) TYPE(*CHAR) LEN(6)
             DCL        VAR(&GET) TYPE(*CHAR) LEN(1)

             DCL        VAR(&$NET) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$NWS) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FSIOP) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$PRT) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$DISK) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$PTF) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$DSKU) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$DIR) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$JOB) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$F1A1) TYPE(*CHAR) LEN(1)
             DCL        VAR(&$POSR) TYPE(*CHAR) LEN(4)
             DCL        VAR(&$MED) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$ASC) TYPE(*CHAR) LEN(3)

             DCL        VAR(&$TIME) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$MODEL) TYPE(*CHAR) LEN(3)

             DCL        VAR(&$XX1) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FLD7) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FLD9) TYPE(*CHAR) LEN(3)
             DCL        VAR(&$FLD0) TYPE(*CHAR) LEN(3)

             DCL        VAR(&$F6A2) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$F6A3) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$F6A4) TYPE(*CHAR) LEN(6)
             DCL        VAR(&$DATE) TYPE(*CHAR) LEN(6)

             DCL        VAR(&$SRLNBR) TYPE(*CHAR) LEN(8)

             DCL        VAR(&LASTSTS) TYPE(*CHAR) LEN(100)
             DCL        VAR(&NEWSTS) TYPE(*CHAR) LEN(100)

             DCL        VAR(&$#JOBQ) TYPE(*DEC) LEN(3 0)
             DCL        VAR(&NBRRCD) TYPE(*DEC) LEN(10 0)

             DCL        VAR(&Q) TYPE(*CHAR) LEN(1) VALUE('''')
             DCL        VAR(&STORE) TYPE(*CHAR) LEN(5)
             DCL        VAR(&#SF) TYPE(*CHAR) LEN(3)
             DCL        VAR(&PGM) TYPE(*CHAR) LEN(256)

             DCL        VAR(&DIASTS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&DIALCLSTS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBSTS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&ACTSTS) TYPE(*CHAR) LEN(4)
             DCL        VAR(&DIRSTS) TYPE(*CHAR) LEN(3)
             DCL        VAR(&IOPRESET) TYPE(*CHAR) LEN(1)

             DCL        VAR(&RCDS) TYPE(*DEC) LEN(10 0)
             DCL        VAR(&FILE) TYPE(*CHAR) LEN(10)
             DCL        VAR(&MBR) TYPE(*CHAR) LEN(10)
             DCL        VAR(&STS) TYPE(*CHAR) LEN(8)
             DCL        VAR(&FTPF) TYPE(*CHAR) LEN(3)

             DCL        VAR(&QMODEL) TYPE(*CHAR) LEN(4)
             DCL        VAR(&IOPSTS) TYPE(*CHAR) LEN(1)
             DCL        VAR(&ALTSRVR) TYPE(*CHAR) LEN(3)
             DCL        VAR(&SKIPBU) TYPE(*CHAR) LEN(1)

             DCL        VAR(&COUNT) TYPE(*DEC) LEN(1 0)
         /*----------------------------------------------------------*/
         /*        RETRIEVE PROGRAM VARIABLES                        */
         /*----------------------------------------------------------*/
         /*                                                          */
             RTVNETA    SYSNAME(&SYSNAM)
             CHGVAR     VAR(&STORE) VALUE(%SST(&SYSNAM 4 5))
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             ENDJOB     JOB(RESET_NWS) OPTION(*IMMED) LOGLMT(0)
             MONMSG     MSGID(CPF0000)

 MAIN:       CALL       PGM(GETSTATUS) PARM(&SMON &SMONDLY &SMONSTS +
                          &SASCSTS &SFSIOPSTS &SRTRADR &SRTRSTS +
                          &SNWSSTS &SPRTDEV &SPRTSTS)
         /*----------------------------------------------------------*/
 NETMON:     IF         COND(&SMONSTS = 'RUN' *OR &SMONSTS = 'DEQW') +
                          THEN(CHGVAR VAR(&$NET) VALUE('Run'))

             IF         COND(&SMONSTS = 'DLYW') THEN(CHGVAR +
                          VAR(&$NET) VALUE('Dly'))

             IF         COND(&SMONSTS = 'HLD') THEN(CHGVAR +
                          VAR(&$NET) VALUE('Hld'))

             IF         COND(&SMONSTS = 'MSGW') THEN(CHGVAR +
                          VAR(&$NET) VALUE('Msg'))

             IF         COND(&SMONSTS = 'Ended' *OR &SMONSTS = ' ') +
                          THEN(DO)
             CHGVAR     VAR(&$NET) VALUE('End')
             ENDSBS     SBS(AUTOSBS) OPTION(*IMMED)
             MONMSG     MSGID(CPF0000)
             DLYJOB     DLY(20)
             STRSBS     SBSD(AUTOSBS)
             MONMSG     MSGID(CPF0000)
             ENDDO
         /*----------------------------------------------------------*/
 PRINTER:    IF         COND(&SPRTSTS = 'Ended' *OR &SPRTSTS = 'End +
                          pending') THEN(CHGVAR VAR(&$PRT) +
                          VALUE('End'))

             IF         COND(&SPRTSTS = 'Varied on') THEN(CHGVAR +
                          VAR(&$PRT) VALUE('Von'))

             IF         COND(&SPRTSTS = 'Varied off') THEN(CHGVAR +
                          VAR(&$PRT) VALUE('Vof'))

             IF         COND(&SPRTSTS = 'Message waiting') +
                          THEN(CHGVAR VAR(&$PRT) VALUE('Msg'))

             IF         COND(&SPRTSTS = 'Held' *OR &SPRTSTS = 'Hold +
                          pending') THEN(CHGVAR VAR(&$PRT) +
                          VALUE('Hld'))

             IF         COND(&SPRTSTS = 'Started') THEN(CHGVAR +
                          VAR(&$PRT) VALUE('Str'))

             IF         COND(&$PRT = 'Str') THEN(DO)
             CHGVAR     VAR(&#SF) VALUE('   ')
             CALL       PGM(CHKOUTQR) PARM(&STORE &#SF)
             IF         COND(&#SF *NE ' ') THEN(CHGVAR VAR(&$PRT) +
                          VALUE(&#SF))
             ENDDO

             IF         COND(&SPRTSTS = 'NONE') THEN(CHGVAR +
                          VAR(&$PRT) VALUE('---'))
         /*----------------------------------------------------------*/
         /* CHECK IF JOB WHERESMAS IS ACTIVE THEN BYPASS TO LINE_ASC */

             RTVJOBACT  JOB(WHERESMAS) STATUS(&JOBSTS)

             IF         COND(&JOBSTS *EQ '*ACTIVE' *OR &JOBSTS *EQ +
                          '*JOBQ') THEN(GOTO CMDLBL(LINE_ASC))

         /*----------------------------------------------------------*/
 MAS:        IF         COND(&SNWSSTS = 'Varied Off' *OR &SNWSSTS = +
                          'Vary Off Pending' *OR &SNWSSTS = 'Vary +
                          On Pending' *OR &SNWSSTS = 'Varied On') +
                          THEN(CHGVAR VAR(&$NWS) VALUE('VoP'))

             IF         COND(&SNWSSTS = 'Active') THEN(CHGVAR +
                          VAR(&$NWS) VALUE('Act'))

             IF         COND(&SNWSSTS = 'Rcypnd' *OR &SNWSSTS = +
                          'Rcycnl' *OR &SNWSSTS = 'Failed' *OR +
                          &SNWSSTS = 'Damaged') THEN(DO)
             CHGVAR     VAR(&$NWS) VALUE('Rcy')

             RTVJOBACT  JOB(RESET_NWS) STATUS(&JOBSTS)
             RTVDTAARA  DTAARA(IOPRESET) RTNVAR(&IOPSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ' *AND &IOPSTS *NE 'Y') THEN(SBMJOB +
                          CMD(CALL PGM(IOPRESET)) JOB(RESET_NWS) +
                          JOBD(LNTJOBD) JOBQ(QBASE))
             ENDDO
         /*----------------------------------------------------------*/
 FSIOP:      IF         COND(&SFSIOPSTS = 'Varied Off' *OR +
                          &SFSIOPSTS = 'Vary Off Pending') +
                          THEN(DO)
             RTVSYSVAL  SYSVAL(QTIME) RTNVAR(&QTIME)
             IF         COND(&QTIME *GE '010000' *AND &QTIME *LT +
                          '060000') THEN(GOTO CMDLBL(LINE_ASC))
             CHGVAR     VAR(&$FSIOP) VALUE('VoF')

             RTVJOBACT  JOB(RESET_NWS) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *EQ '*ACTIVE' *OR &JOBSTS *EQ +
                          '*JOBQ') THEN(GOTO CMDLBL(LINE_ASC))

             RTVJOBACT  JOB(RECFGMAS) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *EQ '*ACTIVE' *OR &JOBSTS *EQ +
                          '*JOBQ') THEN(GOTO CMDLBL(LINE_ASC))

             RTVDTAARA  DTAARA(IOPRESET) RTNVAR(&IOPRESET)
             MONMSG     MSGID(CPF0000)
             IF         COND(&IOPRESET = 'Y') THEN(GOTO +
                          CMDLBL(LINE_ASC))

 CHK_FM_IPL: RTVCFGSTS  CFGD(ETHFSIOP1) CFGTYPE(*LIN) STSCDE(&CFGSTS)
             IF         COND(&CFGSTS *LE 10) THEN(DO)
             CHGVAR     VAR(&COUNT) VALUE(&COUNT + 1)
             DLYJOB     DLY(60)
             IF         COND(&COUNT *LE 5) THEN(GOTO +
                          CMDLBL(CHK_FM_IPL))

             RTVJOBACT  JOB(RESET_NWS) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(SBMJOB CMD(CALL +
                          PGM(IOPRESET)) JOB(RESET_NWS) +
                          JOBD(LNTJOBD) JOBQ(QBASE))
             ENDDO

             ENDDO

             IF         COND(&SFSIOPSTS = 'Vary On Pending' *OR +
                          &SFSIOPSTS = 'Varied On') THEN(CHGVAR +
                          VAR(&$FSIOP) VALUE('VoP'))

             IF         COND(&SFSIOPSTS = 'Active') THEN(CHGVAR +
                          VAR(&$FSIOP) VALUE('Act'))

             IF         COND(&SFSIOPSTS = 'Rcypnd' *OR &SFSIOPSTS = +
                          'Rcycnl' *OR &SFSIOPSTS = 'Failed' *OR +
                          &SFSIOPSTS = 'Damaged  ') THEN(CHGVAR +
                          VAR(&$FSIOP) VALUE('Rcy'))

             RTVCFGSTS  CFGD(ETHFSNET) CFGTYPE(*CTL) STSCDE(&CFGSTS)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(LINE_ASC))
             IF         COND(&CFGSTS = 0) THEN(DO)
             VRYCFG     CFGOBJ(ETHFSNET) CFGTYPE(*CTL) STATUS(*ON)
             MONMSG     MSGID(CPF0000)
             ENDDO

             RTVCFGSTS  CFGD(ETHFSTCP) CFGTYPE(*DEV) STSCDE(&CFGSTS)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(LINE_ASC))
             IF         COND(&CFGSTS = 0) THEN(DO)
             VRYCFG     CFGOBJ(ETHFSTCP) CFGTYPE(*DEV) STATUS(*ON)
             MONMSG     MSGID(CPF0000)
             ENDDO

             RTVCFGSTS  CFGD(ETHFSTCP) CFGTYPE(*DEV) STSCDE(&CFGSTS)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(LINE_ASC))
             IF         COND(&CFGSTS = 30) THEN(DO)
             ENDTCP
             MONMSG     MSGID(CPF0000)
             DLYJOB     DLY(2)
             STRTCP
             MONMSG     MSGID(CPF0000)
             ENDDO

             RTVJOBACT  JOB(RESET_NWS) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *EQ '*ACTIVE' *OR &JOBSTS *EQ +
                          '*JOBQ') THEN(GOTO CMDLBL(LINE_ASC))

 WHERESMAS:  RTVJOBACT  JOB(MAS) STATUS(&JOBSTS)

             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(DO)
             CHGVAR     VAR(&$JOB) VALUE('MAS')
             SBMJOB     CMD(CALL PGM(WHERESMAS)) JOB(WHERESMAS) +
                          JOBQ(QBASE)
             ENDDO

             ELSE       CMD(DO)
             CHGVAR     VAR(&$JOB) VALUE('---')
             CALL       PGM(CHKMASJOB) PARM(&ALTSRVR)
             ENDDO
         /*----------------------------------------------------------*/
 LINE_ASC:   IF         COND(&SASCSTS = 'Varied Off' *OR &SASCSTS = +
                          'Vary Off Pending') THEN(CHGVAR +
                          VAR(&$ASC) VALUE('VoF'))

             IF         COND(&SASCSTS = 'Vary On Pending' *OR +
                          &SASCSTS = 'Varied On') THEN(CHGVAR +
                          VAR(&$ASC) VALUE('VoP'))

             IF         COND(&SASCSTS = 'Active') THEN(CHGVAR +
                          VAR(&$ASC) VALUE('Act'))

             IF         COND(&SASCSTS = 'Rcypnd' *OR &SASCSTS = +
                          'Rcycnl' *OR &SASCSTS = 'Failed' *OR +
                          &SASCSTS = 'Damaged  ') THEN(CHGVAR +
                          VAR(&$ASC) VALUE('Rcy'))
         /*----------------------------------------------------------*/
 DISK:       CHGVAR     VAR(&$DISK) VALUE('---')

             CLRPFM     FILE(QTEMP/ERRLOG)
             MONMSG     MSGID(CPF0000)

             PRTERRLOG  TYPE(*ANZLOG) OUTPUT(*OUTFILE) +
                          OUTFILE(QTEMP/ERRLOG) SELECT(*MEDIA)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(USAGE))

             OVRDBF     FILE(QAANZLOG) TOFILE(QTEMP/ERRLOG)
             CALL       PGM(CHKDSK)

             RTVMBRD    FILE(QTEMP/ERRLOG) NBRCURRCD(&NBRRCD)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(USAGE))

             IF         COND(&NBRRCD *GT 0) THEN(DO)
             CHGVAR     VAR(&$DISK) VALUE('ERR')
             CALL       PGM(SNDERRMSG)
             ENDDO
         /*----------------------------------------------------------*/
 USAGE:      CALL       PGM(RTVDISKR) PARM(&$DSKU)
             MONMSG     MSGID(CPF0000)

             IF         COND(%SST(&$DSKU 1 2) *GT '85') THEN(DO)
             RTVJOBACT  JOB(DLT_HST) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(SBMJOB CMD(CALL +
                          PGM(DLTQHSTCL)) JOB(DLT_HST) +
                          JOBD(LNTJOBD) JOBQ(QBASE))
             ENDDO

             IF         COND(%SST(&$DSKU 1 2) *GT '70') THEN(DO)
             RTVJOBACT  JOB(CLR_JOBLOG) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(SBMJOB CMD(CLROUTQ +
                          OUTQ(QEZJOBLOG)) JOB(CLR_JOBLOG) +
                          JOBD(LNTJOBD) JOBQ(QBASE))
             RTVJOBACT  JOB(DLT_QSC) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(SBMJOB CMD(CALL +
                          PGM(DLTQSCCL)) JOB(DLT_QSC) JOBD(LNTJOBD) +
                          JOBQ(AUTOSBS))
             RTVJOBACT  JOB(DLT_#OBJ) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(SBMJOB CMD(CALL +
                          PGM(DLT#OBJCL)) JOB(DLT_#OBJ) +
                          JOBD(LNTJOBD) JOBQ(AUTOSBS))
             RTVJOBACT  JOB(DLT_#LIB) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(SBMJOB CMD(CALL +
                          PGM(DLT#LIBCL)) JOB(DLT_#LIB) +
                          JOBD(LNTJOBD) JOBQ(AUTOSBS))
             RTVJOBACT  JOB(DLT_IRLIB) STATUS(&JOBSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE' *AND &JOBSTS *NE +
                          '*JOBQ') THEN(SBMJOB CMD(CALL +
                          PGM(DLTIRLIBCL)) JOB(DLT_IRLIB) +
                          JOBD(LNTJOBD) JOBQ(AUTOSBS))
             ENDDO
         /*----------------------------------------------------------*/
 DIRECTORY:  CHGVAR     VAR(&$DIR) VALUE('---')

             RTVDTAARA  DTAARA(DIRSTS) RTNVAR(&DIRSTS)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             CRTDTAARA  DTAARA(LNTPROD/DIRSTS) TYPE(*CHAR) LEN(3) +
                          VALUE('UP ')
             CHGVAR     VAR(&DIRSTS) VALUE('UP ')
             ENDDO

             CRTNWSALS  ALIAS(NETDRIVE) SERVER(MAS) PATH('k:\netdrive')
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(CHKDIR))

             CRTNWSALS  ALIAS(POLDRIVE) SERVER(MAS) PATH('k:\poldrive')
             CRTNWSALS  ALIAS(APPDRIVE) SERVER(MAS) PATH('k:\appdrive')

 CHKDIR:     CD         DIR('/QLANSRV/NETDRIVE')
             MONMSG     MSGID(CPFA0D4 CPF0000) EXEC(DO)
             CHGVAR     VAR(&$DIR) VALUE('DIR')

             IF         COND(&DIRSTS *NE 'DWN') THEN(DO)
             CHGVAR     VAR(&RCDS) VALUE(0)
             CHGVAR     VAR(&STS) VALUE('Inf  ')
             CHGVAR     VAR(&MBR) VALUE('*N')
             CHGVAR     VAR(&FILE) VALUE('DWN')
             CALL       PGM(WRTPOSLOG) PARM(&SYSNAM &FILE &MBR &RCDS +
                          'DIR' &STS)

 CHGDIRDWN:  CHGDTAARA  DTAARA(DIRSTS) VALUE('DWN')
             MONMSG     MSGID(CPF0000) EXEC(DO)
             DLYJOB     DLY(15)
             GOTO       CMDLBL(CHGDIRDWN)
             ENDDO

             ENDDO

             GOTO       CMDLBL(DSTQ)
             ENDDO

             IF         COND(&DIRSTS *NE 'UP ') THEN(DO)
             CHGVAR     VAR(&RCDS) VALUE(0)
             CHGVAR     VAR(&STS) VALUE('Inf  ')
             CHGVAR     VAR(&MBR) VALUE('*N')
             CHGVAR     VAR(&FILE) VALUE('UP')
             CALL       PGM(WRTPOSLOG) PARM(&SYSNAM &FILE &MBR &RCDS +
                          'DIR' &STS)

 CHGDIRUP:   CHGDTAARA  DTAARA(DIRSTS) VALUE('UP ')
             MONMSG     MSGID(CPF0000) EXEC(DO)
             DLYJOB     DLY(15)
             GOTO       CMDLBL(CHGDIRUP)
             ENDDO
             ENDDO
         /*----------------------------------------------------------*/
 DSTQ:       IF         COND(&$JOB = '---') THEN(DO)
             CALL       PGM(CHKDSTQCL) PARM(&$JOB)
             ENDDO
         /*----------------------------------------------------------*/
             IF         COND(&$JOB = '---') THEN(DO)
 JOBMSG:     CALL       PGM(CHKJOBR) PARM(&$JOB &$#JOBQ &SYSNAM)
             MONMSG     MSGID(CPF0000)
             ENDDO

             IF         COND(&$JOB = '---') THEN(CHGVAR VAR(&$JOB) +
                          VALUE(&ALTSRVR))
         /*----------------------------------------------------------*/
 RLSMSG:     IF         COND(&$JOB = '---') THEN(DO)
             IF         COND(&$DIR *NE 'DIR') THEN(DO)

             OVRPRTF    FILE(QSYSPRT) OUTQ(QPRINT)
             DSPLNK     OBJ('/QLANSRV/NETDRIVE/POS/NEWRLS.RLS') +
                          OUTPUT(*PRINT)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(MEDIA))
             DLTSPLF    FILE(QSYSPRT) SPLNBR(*LAST)
             MONMSG     MSGID(CPF0000)
             CHGVAR     VAR(&$JOB) VALUE('Rls')
             ENDDO
             ENDDO
         /*----------------------------------------------------------*/
 MEDIA:      CHGVAR     VAR(&$MED) VALUE('   ')
             RTVDTAARA  DTAARA(LNTPROD/BUERROR) RTNVAR(&$MED)
             MONMSG     MSGID(CPF0000)
             IF         COND(&$MED *EQ '   ') THEN(CHGVAR VAR(&$MED) +
                          VALUE('---'))
         /*----------------------------------------------------------*/
 QSRLNBR:    RTVSYSVAL  SYSVAL(QSRLNBR) RTNVAR(&$SRLNBR)
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/
 QTIME:      RTVSYSVAL  SYSVAL(QTIME) RTNVAR(&$TIME)
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/
 QMODEL:     RTVSYSVAL  SYSVAL(QMODEL) RTNVAR(&QMODEL)
             MONMSG     MSGID(CPF0000)
             CHGVAR     VAR(&$MODEL) VALUE(%SST(&QMODEL 2 3))
         /*----------------------------------------------------------*/
 QMSF:       RTVJOBACT  JOB(QMSF/QMSF) STATUS(&JOBSTS) +
                          ACTJOBSTS(&ACTSTS)
             IF         COND(&JOBSTS *NE '*ACTIVE') THEN(DO)
             STRMSF     NBRMSFJOB(1)
             MONMSG     MSGID(CPF0000)
             IF         COND(&$JOB = '---') THEN(CHGVAR VAR(&$JOB) +
                          VALUE('MSF'))
             ENDDO
         /*----------------------------------------------------------*/
             CALL       PGM(CHKFTPCL) PARM(&FTPF)
 FTPFILES:   IF         COND(&$JOB = '---' *AND &FTPF *NE ' ') THEN(DO)
             CHGVAR     VAR(&$JOB) VALUE(&FTPF)
             ENDDO
         /*----------------------------------------------------------*/
 QDIA:       RTVJOBACT  JOB(QSNADS/QDIA) STATUS(&DIASTS)
             RTVJOBACT  JOB(QSNADS/QDIALOCAL) STATUS(&DIALCLSTS)

             IF         COND((&DIASTS *NE '*ACTIVE') *OR (&DIALCLSTS +
                          *NE '*ACTIVE')) THEN(DO)
             CHGVAR     VAR(&$JOB) VALUE('DIA')
             ENDSBS     SBS(QSNADS) OPTION(*IMMED)
             MONMSG     MSGID(CPF0000)
             DLYJOB     DLY(60)
             STRSBS     SBSD(QSNADS)
             MONMSG     MSGID(CPF0000)
             IF         COND(&$JOB = '---') THEN(CHGVAR VAR(&$JOB) +
                          VALUE('DIA'))
             ENDDO
         /*----------------------------------------------------------*/
 SKIPBU:     RTVDTAARA  DTAARA(LNTPROD/SKIPBU) RTNVAR(&SKIPBU)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             CRTDTAARA  DTAARA(LNTPROD/SKIPBU) TYPE(*CHAR) LEN(1) +
                          VALUE('N')
             GOTO       CMDLBL(SKIPBU)
             ENDDO

             CHGVAR     VAR(&$F1A1) VALUE(&SKIPBU)
         /*----------------------------------------------------------*/
 QDATE:      RTVSYSVAL  SYSVAL(QDATE) RTNVAR(&$DATE)
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/
         /*   CHECK LAST STATUS                                      */
         /*----------------------------------------------------------*/
             CHGVAR     VAR(&NEWSTS) VALUE(&$NET    *CAT +
                                           &$NWS    *CAT +
                                           &$FSIOP  *CAT +
                                           &$PRT    *CAT +
                                           &$PTF    *CAT +
                                           &$DISK   *CAT +
                                           &$DSKU   *CAT +
                                           &$DIR    *CAT +
                                           &$JOB    *CAT +
                                           &$XX1    *CAT +
                                           &$F1A1   *CAT +
                                           &$POSR   *CAT +
                                           &$MED    *CAT +
                                           &$ASC    *CAT +
                                           &$FLD7   *CAT +
                                           &$MODEL  *CAT +
                                           &$FLD9   *CAT +
                                           &$FLD0   *CAT +
                                           &$TIME   *CAT +
                                           &$F6A2   *CAT +
                                           &$F6A3   *CAT +
                                           &$F6A4   *CAT +
                                           &$DATE   *CAT +
                                           &$SRLNBR)

             CRTDTAARA  DTAARA(LNTPROD/LASTSTS) TYPE(*CHAR) LEN(100)
             MONMSG     MSGID(CPF0000)

             RTVDTAARA  DTAARA(LASTSTS) RTNVAR(&LASTSTS)

             IF         COND(&NEWSTS = &LASTSTS) THEN(GOTO +
                          CMDLBL(DELAY))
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
                                &Q *CAT &$XX1    *CAT &Q *BCAT +
                                &Q *CAT &$F1A1   *CAT &Q *BCAT +
                                &Q *CAT &$POSR   *CAT &Q *BCAT +
                                &Q *CAT &$MED    *CAT &Q *BCAT +
                                &Q *CAT &$ASC    *CAT &Q *BCAT +
                                &Q *CAT &$FLD7   *CAT &Q *BCAT +
                                &Q *CAT &$MODEL  *CAT &Q *BCAT +
                                &Q *CAT &$FLD9   *CAT &Q *BCAT +
                                &Q *CAT &$FLD0   *CAT &Q *BCAT +
                                &Q *CAT &$TIME   *CAT &Q *BCAT +
                                &Q *CAT &$F6A2   *CAT &Q *BCAT +
                                &Q *CAT &$F6A3   *CAT &Q *BCAT +
                                &Q *CAT &$F6A4   *CAT &Q *BCAT +
                                &Q *CAT &$DATE   *CAT &Q *BCAT +
                                &Q *CAT &$SRLNBR *CAT &Q *CAT ')')

             SBMRMTCMD  CMD(&PGM) DDMFILE(*COMPANY*)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             RTVSYSVAL  SYSVAL(QTIME) RTNVAR(&QTIME)
             IF         COND(&QTIME *GT '073000' *AND &QTIME *LT +
                          '230000') THEN(CALL PGM(RESETAPPC))
             ENDDO

             RCLRSC
             MONMSG     MSGID(CPF0000)

             CHGDTAARA  DTAARA(LASTSTS) VALUE(&NEWSTS)
             MONMSG     MSGID(CPF0000)

         /*----------------------------------------------------------*/
         /* CHECK TIME TO END                                        */

             RTVSYSVAL  SYSVAL(QTIME) RTNVAR(&QTIME)
             CALL       PGM(GETJOBTMR) PARM(&JOBNAM &STRTIM &ENDTIM +
                          &GET)
             IF         COND(&ENDTIM *NE '000000') THEN(IF +
                          COND(&QTIME *GT &ENDTIM *OR &QTIME *LT +
                          &STRTIM) THEN(GOTO CMDLBL(ENDCLPGM)))

         /*----------------------------------------------------------*/
 DELAY:      DLYJOB     DLY(180)

             GOTO       CMDLBL(MAIN)

 ENDCLPGM:   ENDPGM
