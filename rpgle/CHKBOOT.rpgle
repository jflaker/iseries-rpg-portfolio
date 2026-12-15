     F********************************************************************
     F*  Program:      CHKBOOT                                           |
     F*  Name:         CHECK FOR LAST IPL ON STORE NT SERVER             |
     F*  Application:  IPL                                               |
     F*  Written By:   JEFF FLAKER                                       |
     F*  Date Written: NOT AT THIS RATE                                  |
     F*  Program Type: BATCH                                             |
     F*  Frequency:    AS REQUIRED                                       |
     F*                 APPLIED                                          |
     F********************************************************************
     FINPIPL    UF   E           K DISK
     FIPLDT     IF   F   80        DISK
     d********************************************************************
     d @date           s              6
     d #ipldate        s               d   datfmt(*mdy)
     d #umdy           s               d   datfmt(*mdy)
     I********************************************************************
     IIPLDT     NS
     I                                  5    6  MM
     I                                  8    9  DD
     I                                 13   14  YY
     C********************************************************************
     C     *ENTRY        PLIST
     C                   PARM                    STRNUM            5
     C                   MOVE      STRNUM        STR#              5 0
     C********************************************************************
     C     *DTAARA       DEFINE    NTREBOOT      NTRBT             3 0
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C                   IN        *DTAARA
     C*
     C                   READ      IPLDT                                  90
     C*
     C     *IN90         IFEQ      *ON
     C                   EXSR      CHGIPL
     C                   EXSR      ENDIT
     C                   ENDIF
     C*
     C     *IN90         IFEQ      *OFF
     C*
     C                   eval      @date = mm + dd + yy
     c     *mdy0         move      @date         #ipldate
     C*
     C     *mdy          MOVE      UDATE         #umdy
     C     #umdy         subdur    #ipldate      #days:*d          4 0
     C*
     C     STR#          CHAIN     INPIPL                             78
     C     *IN78         IFEQ      *OFF
     C                   eval      inf6a3 = mm + dd + yy
     C*
     C     #days         IFGT      NTRBT
     C                   MOVE      'RBT'         INNETM
     C                   ELSE
     C                   MOVE      '---'         INNETM
     C                   MOVE      '---'         INNWS
     C                   ENDIF
     C*
     C                   UPDATE    INMIPL
     C                   ENDIF
     C*
     C                   ENDIF
     C*
     C                   EXSR      ENDIT
     C********************************************************************
     C* CHGIPL - CHG INPIPL
     C********************************************************************
     C     CHGIPL        BEGSR
     C*
     C     STR#          CHAIN     INPIPL                             78
     C     *IN78         IFEQ      *OFF
     C                   MOVE      'RBT'         INNETM
     C                   UPDATE    INMIPL
     C                   ENDIF
     C*
     C                   ENDSR
     C********************************************************************
     C* ENDIT - END OF JOB
     C********************************************************************
     C     ENDIT         BEGSR
     C                   SETON                                        LR
     C                   RETURN
     C                   ENDSR
     C********************************************************************
