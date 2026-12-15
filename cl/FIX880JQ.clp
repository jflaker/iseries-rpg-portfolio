/******************************************************************************/
/* PROGRAM:      FIX880JQ                                                     */
/* NAME:         CHECK FOR DUPLICATE RECORDS IN LNTWEK FILE                   */
/* APPLICATION:                                                               */
/* WRITTEN BY:   JEFF FLAKER                                                  */
/* DATE WRITTEN: |2002|08|27|                                                 */
/* PROGRAM TYPE: BATCH                                                        */
/* FREQUENCY:    AS REQUIRED                                                  */
/*               THIS PROGRAM DOES THE FOLLOWING:                             */
/*  READS LNTWEK LOOKING FOR DUPLICATES AND OUTPUTS A REPORT/FILE WITH INFO.  */
/******************************************************************************/
             PGM

             CLRPFM     FILE(FIX880PF)

             OVRDBF     FILE(LNTWEK) SEQONLY(*YES 590)

/* CHECK F/DUPLICATE'S IN  LNTWEK FILE */
             CALL       PGM(FIX880)

/* COUNT # RECORDS IN FIX880PF         */
/************CALL       PGM(FIX881)***NOT IMPLEMENTED YET*/

             ENDPGM
