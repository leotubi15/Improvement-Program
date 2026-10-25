	SUBROUTINE UMGL (ZETA,NSTEP,Y)

	IMPLICIT REAL*8 (A-H,O-Z)
	INTEGER NSTEP,N,I
	REAL*8  MHULL,MLEG,M,K,T
	
	DIMENSION ZETA(NSTEP),Y(NSTEP)

	REAL(8),ALLOCATABLE:: Y1(:),A(:),B(:),C(:),
     *                      D(:),F(:)
	
	ALLOCATE (Y1(NSTEP),A(NSTEP),B(NSTEP),C(NSTEP),
     *          D(NSTEP),F(NSTEP))


	OPEN(10,FILE='1GL.TXT')

	A=0.;B=0.;C=0.;D=0.;Y=0.;Y1=0.;F=0.;N=0.;M=0.


	READ(10,*) MHULL
	READ(10,*) MLEG

	M = MHULL + 1.5*MLEG

	READ(10,*) K
	READ(10,*) AMORT
	READ(10,*) DELTAT

* PROPRIEDADES DO SISTEMA 1GL

	W = (K/M)**.5
	CCR = 2*(K*M)**.5
	EP = AMORT/CCR
	WD = W*((1-EP**2)**.5)

	
* CONATANTES DE INTEGRACAO


	N = NSTEP-1

	DO I=1,N
	F(I)=1000*ZETA(I)
	ENDDO

	DO I=1,1
	  A(I)=(F(I+1)-F(I))/(K*DELTAT)
	  B(I)=(F(I)-AMORT*A(I))/K
	  C(I)=Y(I)-B(I)
	  D(I)=(Y1(I)-A(I)+EP*W*C(I))/WD
	END DO

	T=0.
	DO I=1,N-1
	T=(I)*DELTAT
	Y(I+1)=(EXP(-EP*W*T))*(C(I)*COS(WD*T)+D(I)*SIN(WD*T))+B(I)+A(I)*T
	Y1(I+1)=(EXP(-EP*W*T))*((WD*D(I)-EP*W*C(I))*COS(WD*T)-(WD*C(I)+EP*
     *        W*D(I))*SIN(WD*T))+A(I)
	A(I+1)=(F(I+2)-F(I+1))/(K*T)
	B(I+1)=(F(I+1)-AMORT*A(I+1))/K
	C(I+1)=Y(I+1)-B(I+1)
	D(I+1)=(Y1(I+1)-A(I+1)+EP*W*C(I+1))/WD
	ENDDO

	CLOSE(10)
	
	END SUBROUTINE UMGL