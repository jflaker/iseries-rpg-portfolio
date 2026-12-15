             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : CPUMONCL                          */
         /*                                                          */
         /*   DATE WRITTEN       : 09/27/2005                        */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : MONITOR CPU UTILIZATION           */
         /*   INTERFACE SECTION  : CALLED AS NEEDED                  */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
             DCL        VAR(&SYSNAME) TYPE(*CHAR) LEN(8)
             DCL        VAR(&CPUTHRSHLD) TYPE(*DEC) LEN(3 0)

             DCL        VAR(&CPUUTIL) TYPE(*DEC) LEN(4 1)
             DCL        VAR(&@CPUUTIL) TYPE(*CHAR) LEN(4)
             DCL        VAR(&RCV) TYPE(*CHAR) LEN(100)
             DCL        VAR(&RCV_LEN) TYPE(*CHAR) LEN(4)

             DCL        VAR(&PGMERR) TYPE(*CHAR) LEN(10) +
                          VALUE('CPUHIGH')
             DCL        VAR(&DSTD) TYPE(*CHAR) LEN(40)
             DCL        VAR(&MSG) TYPE(*CHAR) LEN(500)
             DCL        VAR(&DOCD) TYPE(*CHAR) LEN(44)

         /*----------------------------------------------------------*/
         /*        RETRIEVE PROGRAM VARIABLES                        */
         /*----------------------------------------------------------*/
             RTVNETA    SYSNAME(&SYSNAME)

 DTAARA:     RTVDTAARA  DTAARA(CPUTHRSHLD) RTNVAR(&CPUTHRSHLD)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             CRTDTAARA  DTAARA(CPUTHRSHLD) TYPE(*DEC) LEN(3 0) +
                          VALUE(70)
             GOTO       CMDLBL(DTAARA)
             ENDDO

         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
             CHGVAR     VAR(%BIN(&RCV_LEN)) VALUE(100)
             CALL       PGM(QWCRSSTS) PARM(&RCV &RCV_LEN 'SSTS0200' +
                          '*NO' X'00000000')
             CHGVAR     VAR(&CPUUTIL) VALUE(%BIN(&RCV 33 4))
             CHGVAR     VAR(&CPUUTIL) VALUE(&CPUUTIL / 10)
             CHGVAR     VAR(&@CPUUTIL) VALUE(&CPUUTIL)

             IF         COND(&CPUUTIL *GE &CPUTHRSHLD) THEN(DO)
             CHGVAR     VAR(&DSTD) VALUE(&SYSNAME *BCAT '--HIGH CPU')
             CHGVAR     VAR(&DOCD) VALUE(&SYSNAME *BCAT '--HIGH CPU')
             CHGVAR     VAR(&MSG) VALUE('CPU UTILIZATION ON' *BCAT +
                          &SYSNAME *BCAT 'IS AT' *BCAT &@CPUUTIL +
                          *TCAT '%')
             CALL       PGM(DSTMSGR) PARM(&PGMERR &DSTD &MSG &DOCD)
             ENDDO

 ENDCLPGM:   ENDPGM
 
