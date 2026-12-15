      *****************************************************************
      *               |*COMPANY*                                     |*
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH0121                                    |*
      *   DATE CREATED..:  1999-04-14                                |*
      *   S. R. NUMBER..:  8477                                      |*
      *   WRITTEN BY....:  *REDACTED*                                |*
      *   DESCRIPTION...:  RAD ERROR REPORT                          |*
      *                                                               *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 1999-12-14                                 |*
      *   S. R. NUMBER..: 9623                                       |*
      *   CHANGED BY....: SXC                                        |*
      *   DESCRIPTION...: CHANGES TO SHOW RGFS WITHIN PO             |*
      *                                                               *
      *   DATE MODIFIED.: 2002-05-30
      *   S. R. NUMBER..: STONE
      *   CHANGED BY....: JEFF FLAKER
      *   DESCRIPTION...: STORE NUMBER EXPANSION
      *                   WHSRADPF
      *                                                               *
      *   DATE MODIFIED.: 2004-01-28                                 |*
      *   S. R. NUMBER..: UPC expansion                              |*
      *   CHANGED BY....: LXS                                        |*
      *   DESCRIPTION...: Re-compile only                            |*
      *                                                               *
      *****************************************************************
     FWHSRADL3  IF   E           K DISK    RENAME(RWHSRAD:WHS_PO)
     FRADADDL2  IF   E           K DISK
     FWH0120PF  UF A E           K DISK
     F*****************************************************************
     D VBR             S             20    DIM(32750)
     D*
     D VX              S              5  0
      *****************************************************************
     C*
     C                   CLEAR                   VBR
     C                   CLEAR                   VX
     C*
     C     PTYP          IFNE      *BLANKS
     C     PONUM         ANDNE     0
     C     WHSKEY        CHAIN     WHS_PO                             49
     C     *IN49         DOWEQ     *OFF
     C                   EXSR      DATA
     C     WHSKEY        READE     WHS_PO                                 49
     C                   ENDDO
     C*
     C                   ENDIF
     C*
     C                   seton                                            lr
     C                   RETURN
     C*-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
     C*--- SUBROUTINE DATA
     C*-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
     C     DATA          BEGSR
     C*
     C     ASVBR         LOOKUP    VBR                                    48
     C                   IF        NOT %FOUND
     C                   EVAL      VX = VX + 1
     C                   MOVE      ASVBR         VBR(VX)
     C*
     C     ASBIL         CHAIN     RRADADD                            49
     C     *IN49         IFEQ      *ON
     C                   CLEAR                   RACAR
     C                   CLEAR                   RAPRO#
     c                   endif
     C*
     c                   MOVE      ASERR         ERROR
     C     OUTKEY        CHAIN     RWH0120
     C                   IF        NOT %FOUND
     C                   Z-ADD     1             RECTN
     C*
     C                   MOVEL     RACAR         RECAR
     C                   MOVE      RAPRO#        REPRO
     C                   MOVE      ERROR         REERR
     C                   MOVE      ASVNO         REVEN
     C                   MOVE      ASPOT         REPOT
     C                   MOVE      ASPON         REPON
     C                   MOVE      ASPDT         REDATE
     C                   MOVE      ASBIL         REBOL
     C                   MOVE      ASRTV         RERAD
     C                   MOVE      ASRAD         RERGF
     C*
     C                   WRITE     RWH0120
     C                   ELSE
     C                   ADD       1             RECTN
     c                   except    wrkout
     C*
     C                   ENDIF
     C                   ENDIF
     C*
     C                   ENDSR
     C*-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
     C*--- FIRST TIME
     C*-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
     C     *INZSR        BEGSR
     C*
     C     *ENTRY        PLIST
     C                   PARM                    PTYP              1
     C                   PARM                    PO                6
stoneC                   PARM                    WHS               4
     C*
     C                   MOVE      PO            PONUM             6 0
     C                   MOVE      WHS           STORE             4 0
     C*
     C     WHSKEY        KLIST
     C                   KFLD                    STORE             4 0
     C                   KFLD                    PTYP
     C                   KFLD                    PONUM
     C*
     C     OUTKEY        KLIST
     C                   KFLD                    ASRAD
     C                   KFLD                    ASVNO
     C                   KFLD                    ASPOT
     C                   KFLD                    ASPON
     C                   KFLD                    ERROR             3 0
     C*
     C                   ENDSR
      *****************************************************************
     ORWH0120   E            WRKOUT
     O                       RECTN
