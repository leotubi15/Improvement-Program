      SUBROUTINE DEFBETA (PROB, BETA1, BETA2)
      IMPLICIT REAL*8 (A-H,O-Z)
C--------------------------------------------------------------
C     DEFBETA : INICIALIZA O RANGE DE BETA CORRESPONDENTE A PROB
C
C     CHAMADA POR : BETAEQUI
C     PARAMETROS :
C                 PROB - VALOR DA PROBABILIDAE
C                 BETA1 - LIM. INF. DA  VARIV. NORMAL REDUZIDA
C                 BETA2 - LIM. SUP. DA  VARIA. NORMAL REDUZIDA
C
C--------------------------------------------------------------
C
      IF (PROB.GT.0.49 .AND. PROB.LT.0.6) THEN
         BETA1 =-0.02
         BETA2 = 0.26
         RETURN
      ENDIF
      IF (PROB.GE.0.60 .AND. PROB.LT.0.7) THEN
         BETA1 = 0.25
         BETA2 = 0.55
         RETURN
      ENDIF
      IF (PROB.GE.0.70 .AND. PROB.LT.0.8) THEN
         BETA1 = 0.50
         BETA2 = 0.86
         RETURN
      ENDIF
      IF (PROB.GE.0.80 .AND. PROB.LT.0.85) THEN
         BETA1 = 0.83
         BETA2 = 1.05
         RETURN
      ENDIF
      IF (PROB.GE.0.85 .AND. PROB.LT.0.90) THEN
         BETA1 = 1.00
         BETA2 = 1.35
         RETURN
      ENDIF
      IF (PROB.GE.0.90 .AND. PROB.LT.0.92) THEN
         BETA1 = 1.27
         BETA2 = 1.45
         RETURN
      ENDIF
      IF (PROB.GE.0.92 .AND. PROB.LT.0.94) THEN
         BETA1 = 1.38
         BETA2 = 1.58
         RETURN
      ENDIF
      IF (PROB.GE.0.94 .AND. PROB.LT.0.96) THEN
         BETA1 = 1.53
         BETA2 = 1.80
         RETURN
      ENDIF
      IF (PROB.GE.0.96 .AND. PROB.LT.0.98) THEN
         BETA1 = 1.72
         BETA2 = 2.10
         RETURN
      ENDIF
      IF (PROB.GE.0.98 .AND. PROB.LT.0.99) THEN
         BETA1 = 2.00
         BETA2 = 2.40
         RETURN
      ENDIF
      IF (PROB.GE.0.99 .AND. PROB.LT.0.999) THEN
         BETA1 = 2.28
         BETA2 = 3.12
         RETURN
      ENDIF
      IF (PROB.GE.0.999 .AND. PROB.LT.0.9999) THEN
         BETA1 = 3.05
         BETA2 = 3.75
         RETURN
      ENDIF
      IF (PROB.GE.0.9999 .AND. PROB.LT.0.99999) THEN
         BETA1 = 3.65
         BETA2 = 4.30
         RETURN
      ENDIF
      IF (PROB.GE.0.99999 .AND. PROB.LT.0.999999) THEN
         BETA1 = 4.25
         BETA2 = 4.80
         RETURN
      ENDIF
      IF (PROB.GE.0.999999 .AND. PROB.LT.0.9999999) THEN
         BETA1 = 4.70
         BETA2 = 5.25
         RETURN
      ENDIF
      BETA1 = 5.00
      BETA2 = 10.00
      RETURN
      END
