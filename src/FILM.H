C  ---- (VF2) water film removed by SWITCH at nodes that dry out, still to
C       be delivered to the soil by PONDUPD (volumes, m3).
C       FILMP = at the last accepted step, FILMREM = not delivered in the
C       current step, FILMNEW = removed in the current step
      REAL*8 FILMP(NODMAX),FILMREM(NODMAX),FILMNEW(NODMAX)
      COMMON /FILMC/ FILMP,FILMREM,FILMNEW
C  ---- (VF3) film delivered as Neumann flux in the current attempt; if
C       the node ends the step as Dirichlet (re-ponded) that flux is not
C       in its back-calculated ATMACT, so the film returns to the surface
      REAL*8 FILMDEL(NODMAX)
      COMMON /FILMD/ FILMDEL
C  ---- (DEBT) surface-cell water debt: water already infiltrated by the
C       subsurface but missing in the cell (negative routed volume).
C       Repaid by the next water reaching the cell instead of clipping.
C       CDEBTP = committed at the last accepted step, CDEBT = working.
      REAL*8 CDEBTP(MAXCEL),CDEBT(MAXCEL)
      COMMON /CDEBTC/ CDEBTP,CDEBT
