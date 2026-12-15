/*                                                      */
/*   DATE MODIFIED.: 2002-04-25                         */
/*   S. R. NUMBER..: STONE                              */
/*   CHANGED BY....: JEFF FLAKER                        */
/*   DESCRIPTION...: STORE NUMBER EXPANSION             */
/*                     RECOMPILE                        */

             PGM
             CALL       PGM(SLS133) /* DELETE REG,DIST,CHAIN */
             CALL       SLS131      /* CREATE REG,DIST,CHAIN */
             RGZPFM     INVWFC
             MONMSG     CPF0000
             ENDPGM
