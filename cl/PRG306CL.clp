/*===================================================================*/
/*===================================================================*/
/*                                                                   */
/*                 |*COMPANY*                                       |*/
/*                                                                   */
/*===================================================================*/
/*===================================================================*/
/*                                                                   */
/*        PROGRAM NAME..:  PRG306CL                                 |*/
/*        DATE CREATED..:  2000-12-07                               |*/
/*        S. R. NUMBER..:                                           |*/
/*        WRITTEN BY....:  *REDACTED*                                  |*/
/*        DESCRIPTION...:  PURGE WHSPEXPF                           |*/
/*                                                                   */
/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */
/* * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * * */
/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */
/**                                                                  */
/**   DATE MODIFIED.: 2002-04-23                                    |*/
/**   S. R. NUMBER..: STONE                                         |*/
/**   CHANGED BY....: JEFF FLAKER                                   |*/
/**   DESCRIPTION...: STORE NUMBER EXPANSION                        |*/
/**                                                                  */
/*********************************************************************/
             PGM

             CALL       PGM(PRG306)

             RCLACTGRP  ACTGRP(*ELIGIBLE)
             MONMSG     MSGID(CPF0000)

             RCLRSC
             MONMSG     MSGID(CPF0000)

             RGZPFM     FILE(WHSPEXPF)
             MONMSG     MSGID(CPF0000)

             ENDPGM
