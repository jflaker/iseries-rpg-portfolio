/* CHANGED 09/02/93..*REDACTED*                             */
/*   &LOC CHANGED FROM 5/0 TO 3/0 */

/* CHANGED 1998-01-06 *REDACTED* #7303   - Y2K MODS             */

/* CHANGED 1998-01-06 JFLAKER  STONE  - STR NUM EXPANSION   */

             PGM

             DCL        VAR(&LOC) TYPE(*DEC) LEN(4 0)
             DCL        VAR(&FDATE) TYPE(*DEC) LEN(8 0) /* 7303  */
             DCL        VAR(&TDATE) TYPE(*DEC) LEN(8 0) /* 7303  */
             DCL        VAR(&COPY) TYPE(*DEC) LEN(2 0)
             DCL        VAR(&CANCD) TYPE(*CHAR) LEN(6)
             DCL        VAR(&TITLE) TYPE(*CHAR) LEN(40) +
                          VALUE('           Work Volume +
                          Report           ')

/* 7303      DCL        VAR(&FDATE) TYPE(*DEC) LEN(6 0)           */
/* 7303      DCL        VAR(&TDATE) TYPE(*DEC) LEN(6 0)           */

             CALL       PGM(WHS165) PARM(&LOC &FDATE &TDATE &COPY +
                          &CANCD &TITLE)
             IF         COND(&CANCD *EQ 'CANCEL') THEN(GOTO +
                          CMDLBL(END))

             CHGDTAARA  DTAARA(*LDA (501 10)) VALUE('WRK_VOLUME')
             CALL       PGM(SBM004) PARM('WHS110JQ' &LOC &FDATE +
                          &TDATE &COPY)
             CALL       PGM(MSGJOBQ) PARM('WRK_VOLUME')
             CHGDTAARA  DTAARA(*LDA (501 10)) VALUE('          ')

 END:        ENDPGM
