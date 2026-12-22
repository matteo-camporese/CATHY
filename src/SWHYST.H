C  ---- (HYST) SWITCH hysteresis: node frozen after a Dirichlet<->Neumann change
C       within the current FLOW3D call (one time-step attempt)
      LOGICAL SWFROZ(NODMAX)
      COMMON /SWHYST/ SWFROZ
