      *****************************************************************
      *               |*COMPANY*                                     |*
      *****************************************************************
      *                                                               *
      *   PROGRAM NAME..:  WH0123                                    |*
      *   DATE CREATED..:  1999-12-14                                |*
      *   S. R. NUMBER..:  9623                                      |*
      *   WRITTEN BY....:  SXC                                       |*
      *   DESCRIPTION...:  RAD ERROR REPORT                          |*
      *                                                               *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *   DATE MODIFIED.: 2002-05-30                                 |*
      *   S. R. NUMBER..: STONE                                      |*
      *   CHANGED BY....: JEFF FLAKER                                |*
      *   DESCRIPTION...: STORE NUMBER EXPANSION                     |*
      *                   WHSRADPF                                    *
      *                                                               *
      *   DATE MODIFIED.: 2004-02-03                                 |*
      *   S. R. NUMBER..: upcconv                                    |*
      *   CHANGED BY....: kxh                                        |*
      *   DESCRIPTION...: compile                                    |*
      *****************************************************************
     FWHSRADL9  IF   E           K DISK    RENAME(RWHSRAD:WHS_RAD)
     FRADADDL2  IF   E           K DISK
     FWH0123PF  UF A E           K DISK
     F*****************************************************************
     D VBR             S             20    DIM(32750)
     D*
     D VX              S              5  0
      *****************************************************************
     C*
     C                   CLEAR                   VBR
     C                   CLEAR                   VX
     C*
     C     WHSKEY        CHAIN     WHS_RAD                            47
     C     *IN47         DOWEQ     '0'
     C                   EXSR      DATA
     C     WHSKEY        READE     WHS_RAD                                47
     C                   ENDDO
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
     C     OUTKEY        CHAIN     RWH0123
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
     C                   WRITE     RWH0123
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
     C                   PARM                    INRAD             8
     C                   PARM                    WHS               4
     C*
     C                   MOVE      WHS           STORE             4 0
     C*
     C     WHSKEY        KLIST
     c                   KFLD                    STORE
     C                   KFLD                    INRAD
     C*
     C     OUTKEY        KLIST
     C                   KFLD                    ASVNO
     C                   KFLD                    ASPOT
     C                   KFLD                    ASPON
     C                   KFLD                    ERROR             3 0
     C*
     C                   ENDSR
     ORWH0123   E            WRKOUT
     O                       RECTN
