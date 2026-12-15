/******************************************************************************/
/* PROGRAM:      FIX880CL                                                     */
/* NAME:         SUBMIT FIX880JQ CHECK FOR DUPLICATE MASTERS IN LNTWEK FILE   */
/* APPLICATION:                                                               */
/* WRITTEN BY:   JEFF FLAKER                                                  */
/* DATE WRITTEN: |2002|08|27|                                                 */
/* PROGRAM TYPE: BATCH                                                        */
/* FREQUENCY:    AS REQUIRED                                                  */
/*      THIS PROGRAM DOES THE FOLLOWING:                                      */
/*  SUBMITS FIX880JQ CHECK FOR DUPLICATE MASTERS IN LNTWEK FILE               */
/******************************************************************************/
             PGM

             CALL       PGM(SBM000) PARM('FIX880JQ')
             CALL       PGM(MSGJOBQ) PARM('FIX880JQ')

             ENDPGM
