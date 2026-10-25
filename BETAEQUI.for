      SUBROUTINE BETAEQUI(PROB,BETA,ISTAT)
c------------------------------------------------------------------------
c     betaequi : rotina para calcular a variavel reduzida equivalente
c                a uma certa probabilidade para a dist. normal de gauss
c                padrao.
c                Inversa da dist. normal padrao acumulativa.
c
c     autor    : luis sagrillo ( / / 89 )
c
c     entrada  :
c                prob - valor da probabilidade
c
c     saida    :
c                beta - variavel reduzida equivalente
c                istat- status de saida 0 - ok 1 - not ok
c
c
c------------------------------------------------------------------------
      IMPLICIT REAL*8 (A-H,O-Z)
      PARAMETER (JMAX=4000)
c
      ISTAT = 0
      IF ( PROB .LT. .50 ) THEN
         PROBA = PROB
         PROB = 1.0 - PROB
         XV = -1.0
      ELSE
         XV = 1.0
      ENDIF
C
      TOL = (1-PROB)*1E-5
C
      CALL DEFBETA (PROB,BETA1,BETA2)
C
      DO 11 J = 1,JMAX
        DX = BETA2-BETA1
        DX = DX*.5
        BETA = BETA1+DX
        PR   = BETA
        CALL PNORM ( 1, BETA, 0.D0, PR )
        TOLI = ABS( (PR-PROB )/PROB )
        IF ( TOLI.LT.TOL) GOTO 20
        IF(PR .LE. PROB) BETA1 = BETA
        IF(PR .GT. PROB) BETA2 = BETA
11    CONTINUE
      WRITE(*,*) 
      WRITE(*,*) 'WARNING ** INVERSION TROUBLE ** '
	WRITE(*,*) '** NEW SEARCH POINT INITIALIZED **'
	ISTAT = 1
20    CONTINUE
      IF ( XV .LT. 0.0 ) THEN
         BETA = -BETA
         PROB = PROBA
      ENDIF
      RETURN
      END
