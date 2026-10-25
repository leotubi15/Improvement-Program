      SUBROUTINE COMP_HER (A1, A2, A3, XME, XDP, XSK, XKU, F0, VMAMPH3)
      IMPLICIT REAL*8 (A-H,O-Z)
	LOGICAL HERM
	VM = 1
	PI = DACOS(-1.D0)
C
C-----POR HERMITE
C
C     TESTE SE O POL. EH MONOTONICO      
C
      B2 = A2*A2
	B3 = 3.D0*A3*(A1-3.D0*A3)
	AAA = A1+A2+A3
C
      IF (AAA.NE.0.D0) THEN
	   IF (B2.LT.B3) THEN
	      HERM =.TRUE.
	   ELSE
C
C--------SOLUCAO APROXIMADA DE WINTERSTEIN
C
            WRITE(6,117)
            HERM = .FALSE.
	      GOTO 80
            C40 = (((1.D0+1.25D0*(XKU-3.D0))**(1.D0/3.D0))-1.D0)/10.D0
	      EX  = 1.D0-(XKU**0.8D0)*0.10D0
	      VI  = (1.D0-(1.43D0*XSK*XSK/(XKU-3.D0)))
	      IF (VI.LT.0.D0) THEN
	         C4 = 0.0D0
	      ELSE
 	         C4  = C40*(VI**EX)
	      ENDIF
	      V1  = 1.D0 - 0.15D0*DABS(XSK) + 0.3D0*XSK*XSK
	      V2  = 1.D0 + 0.2D0*(XKU-3.D0)
	      C3  = (XSK/6.D0)*(V1/V2)
	      XKP = 1.D0/DSQRT(1.D0+2.D0*C3*C3+6.D0*C4*C4)
	      A1 = XKP
	      A2 = XKP*C3
	      A3 = XKP*C4
            HERM = .TRUE.
	      WRITE(6,191) TITULO
	      WRITE(6,192) 0.0,A1,A2,A3
80          CONTINUE
	   ENDIF
	ELSE
	   HERM =.FALSE.
      ENDIF
C
191   FORMAT (//,
     *        5X,'*** WARNING: EXACT SOLUTION FOR HEMITE MODEL',
     *           ' NON-MONOTONIC FOR ',A6,/,
     *        5X,'    APPROXIMATE WINTERSTEIN SOLUTION ADOPETED',//)
192   FORMAT ( /,10X,'NEW HERMITE POLYNOMIALS COEFFICIENTS',//,
     *           10X,'A0 = ',G12.5,/,10X, 'A1 = ',G12.5,/,
     *           10X,'A1 = ',G12.5,/,10X, 'A4 = ',G12.5)
117   FORMAT(//,5X,'*** UNSTABLE SOLUTION FOR HERMITE MODEL ***',//)
C
      IF (HERM) THEN		   
C
	   XN = F0*10800.D0
	   AUX  = DSQRT(2.D0*LOG(XN)) 
	   AUX1 = DSQRT(2.D0*LOG(XN))
	   AUX2 = (AUX1 +(0.5772D0/AUX1))
	   CALL NORIGH(A1,A2,A3,AUX1,X1,1)  
	   CALL NORIGH(A1,A2,A3,AUX2,X2,1)  
         VMAMEH3 = X2*XDP  
	   VMAMPH3 = X1*XDP
	   VMADPH3 = PI*(VMAMEH3-VMAMPH3)/(0.5772D0*DSQRT(6.D0))
	   VMAALH3 = 0.5772D0/(VMAMEH3-VMAMPH3)
         VMAMEH3 = XME + X2*XDP*VM  
	   VMAMPH3 = XME + X1*XDP*VM
	ELSE
         VMAMEH3 = 99999.D0  
	   VMAMPH3 = 99999.D0
	   VMADPH3 = 99999.D0
	   VMAALH3 = 99999.D0
         VMAMEHT = 99999.D0  
	   VMAMPHT = 99999.D0
	   VMADPHT = 99999.D0
	   VMAALHT = 99999.D0
	ENDIF
C
      RETURN
	END