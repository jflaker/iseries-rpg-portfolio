             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : FTPINQCL1                         */
         /*                                                          */
         /*   DATE WRITTEN       : |10|16|2000|                     */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   :                                   */
         /*   INTERFACE SECTION  :                                   */
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/

             CRTDTAARA  DTAARA(QTEMP/FTPINQSTS) TYPE(*CHAR) LEN(10) +
                          VALUE(' ')
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(ENDCLPGM))

 ENDCLPGM:   CALL       PGM(FTPINQR)
             ENDPGM
