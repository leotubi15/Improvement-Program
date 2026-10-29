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
      SUBROUTINE ANEST(PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VEL,XKM,AREA,ACEL
     &                ,NSTEP,DT,VCOR,WIND,ITW,AREAW,NS)
************************************************************************
**   A N E S T  :    A N Á L I S E   E S T R U T U R A L              **
************************************************************************
**   TIPO "STANDARD GRAPHICS APPLICATION" OU "QUICKWIN APPLICATION"   **
************************************************************************
* VARIÁVEIS GLOBAIS:                                                   *
*  A(I).... ÁREA DA SEÇÃO DO ELEMENTO I                                *
*  E(I).... MÓDULO DE ELASTICIDADE DO ELEMENTO I                       *
*  ESF(I,J) ESFORÇO DIREÇÃO I ELEMENTO J                               *
*  F....... VETOR DE FORÇAS                                            *
*  FA(I,J). FORÇA APLICADA (CARGA NODAL) I NA DIREÇÃO J                *
*  FP(I)... FORCA DE PROTENSÃO NO ELEMENTO I                           *
*  G(I,J).. G.L. GLOBAL DO ELEMENTO I NA DIREÇÃO J                     *
*  GLN..... NÚMERO DE GRAUS DE LIBERDADE POR NÓS                       *
*  IV(I,J). INDICADOR DO VÍNCULO DO NÓ I NA DIREÇÃO J (0=LIVRE, 1=IMP.)*
*  IZ(I)... INÉRCIA DA SEÇÃO DO ELEMENTO I                             *
*  NEL..... NÚMERO DE ELEMENTOS                                        *
*  NELP.... NÚMERO DE ELEMENTOS DE PÓRTICO                             *
*  NELT.... NÚMERO DE ELEMENTOS DE TRELIÇA                             *
*  NGL..... NÚMERO DE GRAUS DE LIBERDADE                               *
*  NNO..... NÚMERO DE NÓS                                              *
*  NNV..... NÚMERO DE NÓS VINCULADOS                                   *
*  NO(I,J)..NÓ I DO ELEMENTO J                                         *
*  NV(I)... NÚMERO DO I-ÉSIMO NÓ VINCULADO                             *
*  QX(I)... CARGA DISTRIBUÍDA DIR. X NO ELEMENTO I                     *
*  QY(I)... CARGA DISTRIBUÍDA DIR. Y NO ELEMENTO I                     *
*  SG...... MATRIZ DE RIGIDEZ GLOBAL                                   *
*  TE(I)... TIPO DO ELEMENTO I (PÓRTICO=1, TRELIÇA=2)                  *
*  U....... VETOR DE DESLOCAMENTOS                                     *
*  X(I).... COORDENADA X DO NÓ I                                       *
*  Y(I).... COORDENADA Y DO NÓ I                                       *
************************************************************************
*  ESTRUTURA DO PROGRAMA:     ANEST--+--> NOS                          *
*                                    |--> ELEMENTOS                    *
*                                    |--> SISTEMA ----+                *
*                                    |--> GAUSS       |--> PORT2D      *
*                                    |--> ESFORCOS ---+--> TREL2D      *
*                                    |--> PLOTAR                       *
************************************************************************

	IMPLICIT NONE
* DEFINIR VARIÁVEIS GLOBAIS
	INTEGER I,J,K,N
      INTEGER NNO,NEL,NGL,NNV,GLN,NELT,NELP,NELM,NNC
	INTEGER IOUT,NP,NMV,NPF
	INTEGER ITM,INP,TANA,ITW
	REAL(8) DT,VCOR,AREAW,NS
	INTEGER,ALLOCATABLE:: NV(:),IV(:,:),NO(:,:),TE(:),G(:,:) 
      REAL(8),ALLOCATABLE:: X(:),Y(:),E(:),A(:),IZ(:),FA(:,:),SG(:,:),
     &                      F(:),U(:),ESF(:,:),FP(:),QX(:),QY(:),KX(:),
     &                      KY(:),KZ(:),X1(:),Y1(:),ESFAC(:,:),RAA(:),
     &                      ME(:),MG(:,:),VEC(:,:),EIGN(:),EIGO(:),
     &                      VMMOD(:),VKMOD(:),VFMOD(:,:),TA(:),SG1(:,:),
     &                      MG1(:,:),DESLR(:),SG2(:,:)

C-----------------------------------
	INTEGER NSTEP
      REAL*8 PROF
      CHARACTER*1 AGFSN
      REAL*8 AGF
      INTEGER IT
      REAL*8 XKD
      REAL*8 DIAM
      REAL*8 ELEV(NSTEP)
      REAL*8 VEL(NSTEP,2*FLOOR(PROF))
      REAL*8 XKM
      REAL*8 AREA
      REAL*8 ACEL(NSTEP,2*FLOOR(PROF))
	REAL*8 WIND(NSTEP)
C-----------------------------------

* ABRIR ARQUIVOS
      OPEN(111,FILE='ANEST.DAT',STATUS='UNKNOWN')
	OPEN(1,FILE='ANEST.TMP',STATUS='UNKNOWN')
      OPEN(2,FILE='ANEST.SAI',STATUS='UNKNOWN')

* LIMPEZA DOS COMENTÁRIOS NO ARQ ENTRADA
	CALL BLRMRK(111,1)

* LEITURA DO TIPO DE ANÁLISE DINAMICA 
	READ (1,*) TANA

* DIMENSIONAR VETORES E MATRIZES 
      READ (1,*) NNO,NEL
 	GLN=3
	NGL=GLN*NNO
	ALLOCATE (IV(NNO,GLN),X(NNO),Y(NNO),FA(NNO,GLN),NV(NNO),NO(2,NEL),
     &          TE(NEL),G(NEL,2*GLN),E(NEL),A(NEL),IZ(NEL),FP(NEL),
     &          ESF(6,NEL),QX(NEL),QY(NEL),SG(NGL,NGL),F(NGL),U(NGL),
     &          KX(NEL),KY(NEL),KZ(NEL),X1(NNO),Y1(NNO),ESFAC(6,NEL),
     &          RAA(NGL),ME(NEL),MG(NGL,NGL),VEC(NGL,NGL),EIGN(NGL),
     &          EIGO(NGL),VMMOD(NGL),VKMOD(NGL),VFMOD(NGL,1),SG1(NGL,NGL
     &          ),MG1(NGL,NGL),DESLR(NGL),SG2(NGL,NGL))

* LER E IMPRIMIR DADOS DOS NÓS (COORDENADAS, VÍNCULOS E CARGAS)
      CALL NOS (NNO,NNV,X,Y,FA,IV,NV,GLN,X1,Y1,NNC)

* LER E IMPRIMIR DADOS DOS ELEMENTOS (INCIDÊNCIAS E CARGAS)
      CALL ELEMENTOS (NEL,E,A,IZ,FP,NO,TE,G,NGL,QX,QY,NELT,NELP,NELM,KX,
     &                KY,KZ,ME,NMV)

* FORMAR SISTEMA DE EQUAÇÕES
      CALL SISTEMA (X,Y,E,A,IZ,SG,F,FA,NO,IV,TE,NGL,NNO,NEL,G,GLN,FP,QX,
     &              QY,KX,KY,KZ,ESF,ME,MG,SG1,MG1)                        

*     INCLUI A PARCELA ESTÁTICA
      DESLR=0.D0

* RESOLVER PROBLEMA DE AUTOVALOR E AUTOVETOR
	CALL JACOB (SG,MG,VEC,EIGN,EIGO,NGL,2,NGL)

* RESOLVE O SISTEMA DINAMICO POR SUPERPOSIÇÃO MODAL
	IF (TANA.EQ.1) THEN
	CALL MODAL (VEC,EIGO,EIGN,NGL,NMV,X1,Y1,NO,NEL,NNO,X,Y)	
	CALL MKMODAL(VEC,SG1,MG1,NGL,NMV,VMMOD,VKMOD,NNO)
	CALL RUNGE(NGL,NMV,VMMOD,VKMOD,VFMOD,VEC,X1,Y1,NO,NEL,NNO,
     &           X,Y,DT,PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VEL,
     &           XKM,AREA,ACEL,NSTEP,SG1,NNV,NV,IV,X,Y,E,A,
     &           IZ,TE,G,FP,QX,QY,NELT,NELP,F,VCOR,WIND,ITW,AREAW
     &           ,NS,DESLR) 

	ENDIF

* RESOLVE O SISTEMA DINAMICO POR NEWMARK
	IF (TANA.EQ.2) THEN
	CALL NEWMARK(NGL,NMV,VEC,X1,Y1,NO,NEL,NNO,X,Y,DT,
     &           PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VFMOD,
     &           VEL,XKM,AREA,ACEL,NSTEP,SG1,NNV,NV,IV,
     &           X,Y,E,A,IZ,TE,G,FP,QX,QY,NELT,NELP,MG1
     &           ,GLN,EIGN,F,VCOR,WIND,ITW,AREAW,NS)
	ENDIF

	DEALLOCATE(IV,X,Y,FA,NV,NO,TE,G,E,A,IZ,FP,ESF,QX,QY,SG,F,U,KX,KY,
     &          KZ,X1,Y1,ESFAC,RAA,ME,MG,VEC,EIGN,EIGO,VMMOD,VKMOD,VFM
     &          OD,SG1,MG1,DESLR,SG2)
      END
      SUBROUTINE ASSEMBLMN(NW,WN,FTN,BN,BP,AN,WCJ,FTJ,YJ,DW,DT,NSTEPS,ST
     &                    ,AV)
C----------------------------------------------------------------------
C
C     ASSEMBLY FOR 1D IFFT
C     PAPER: 2010 Agarwal & Manuel
C
C       PARAMETROS:
C               INPUT:          
C                  NW     - NUMERO DE FREQUENCIAS
C                  WN     - FREQUENCIAS DISCRETAS
C				 FTN    - FASES ALEATORIAS
C				 BN,BP  - TRANSFER FUNCTIONS
C                  AN     - AMPLITUDES DOS HARMONICOS
C			  OUTPUT:
C				 WCJ    - VETOR DE FREQUENCIAS CONDENSADO
C				 FTJ    - VETOR DE FASES ALEATÓRIAS CONDENSADO
C				 YJ     - VETOR DE AMPLITUDES CONDENSADO
C
C----------------------------------------------------------------------

	IMPLICIT REAL*8 (A-H,O-Z)

	DOUBLEPRECISION WN(NW),FTN(NW),BN(NW,NW),BP(NW,NW),AN(NW)

	DOUBLEPRECISION ST(NSTEPS)
	COMPLEX*16 CSUM

	COMPLEX*16, ALLOCATABLE,DIMENSION(:) :: CZW,CWDT,CZWN,CWDTN
	DOUBLEPRECISION,DIMENSION(:),ALLOCATABLE::WCJP,WCJN,YJPS,YJNS
	DOUBLEPRECISION,DIMENSION(:),ALLOCATABLE::AUXP,AUXN,YJP,YJN
	DOUBLEPRECISION,DIMENSION(:),ALLOCATABLE::AUXPS,AUXNS,FTNN
	INTEGER AV

	ALLOCATE(CZW(2*NW),CWDT(2*NW),CZWN(2*NW),CWDTN(2*NW))
	ALLOCATE (WCJP(2*NW),WCJN(2*NW),YJPS(2*NW),YJNS(2*NW))
	ALLOCATE (AUXP(2*NW),AUXN(2*NW),YJP(2*NW), YJN(2*NW))
	ALLOCATE(AUXPS(2*NW),AUXNS(2*NW),FTNN(NW))

C
C	ZERA VETORES
C
	CSUM=(0.D0,0.D0);CZW=(0.D0,0.D0);CWDT=(0.D0,0.D0)
      CZWN=(0.D0,0.D0);CWDTN=(0.D0,0.D0)
	WCJP=0.D0;WCJN=0.D0;YJPS=0.D0;YJNS=0.D0
	WCJ=0.D0;FTJ=0.D0;YJ=0.D0;AUXP=0.D0;AUXN=0.D0;YJP=0.D0;YJN=0.D0
	AUXPS=0.D0;AUXNS=0.D0;ST=0.D0

C
C	TERMOS POSITIVOS
C
	DO M = 1,NW
	AUXP=0;AUXPS=0
	J=0
	  DO N = 1,NW
		J=M+N
		AUXP(J) = AN(M)*AN(N)*BP(M,N)*DCOS(FTN(M)+FTN(N))
	    AUXPS(J)= AN(M)*AN(N)*BP(M,N)*DSIN(FTN(M)+FTN(N))
	  ENDDO
	    DO I=1,2*NW
		YJP(I) = YJP(I) + AUXP(I)
		YJPS(I)= YJPS(I)+ AUXPS(I)
	    ENDDO
	ENDDO

C
C	TERMOS NEGATIVOS
C
	DO M = 1,NW
	AUXN=0;AUXNS=0
	J=0
	  DO N = 1,NW
		IF(N.EQ.M) THEN
	    ELSE
		J=ABS(M-N)
	      IF(M.GT.N) THEN
		  FTNN(J)=(FTN(M)-FTN(N))
	      ELSE
		  FTNN(J)=-(FTN(M)-FTN(N))
		  ENDIF
		  AUXN(J) =AN(M)*AN(N)*BN(M,N)*DCOS(FTNN(J))+AUXN(J)
		  AUXNS(J)=AN(M)*AN(N)*BN(M,N)*DSIN(FTNN(J))+AUXNS(J)
	    ENDIF
	  ENDDO
	    DO I=1,NW
		YJN(I) = YJN(I) + AUXN(I)
		YJNS(I)= YJNS(I)+ AUXNS(I)
	    ENDDO
	ENDDO

C
C	PARA A FREQUENCIA E FASE POSITIVAS
C
	DO M=1,NW
	J=0
	  DO N=1,NW
	    J=M+N
          WCJP(J) = WN(M)+WN(N)
	   	IF(N.EQ.M) THEN
	    ELSE
		J=ABS(M-N)
	      IF(M.GT.N) THEN
		  WCJN(J) = (WN(M)-WN(N))
	      ELSE
		  WCJN(J) =-(WN(M)-WN(N))
		  ENDIF
		ENDIF       
	  ENDDO
	ENDDO

C
C	GERADOR DE IFFT PARA CADA TERMO POS. E NEG.
C
	SOMA=0.D0
      DO J = 1, 2*NW
	   RRE = DCOS(WCJP(J)*DT)
	   RIM = DSIN(WCJP(J)*DT)
	   CWDT(J) = DCMPLX(RRE,RIM)
	   RRE = YJP(J)
	   RIM = YJPS(J)
	   CZW(J) = DCMPLX(RRE,RIM)
	   SOMA = SOMA + RRE
	ENDDO

      ST(1) = SOMA

	SOMA=0.D0
      DO J = 1, NW
	CALL DRNUN(1,FA)
	   RRE = DCOS(WCJN(J)*DT)
	   RIM = DSIN(WCJN(J)*DT)
	   CWDTN(J) = DCMPLX(RRE,RIM)
	   RRE = YJN(J)
	   RIM = YJNS(J)
	   CZWN(J) = DCMPLX(RRE,RIM)
	   SOMA = SOMA + RRE
	ENDDO

      ST(1) = ST(1) + SOMA

      DO I = 2, NSTEPS
	   CSUM = (0.D0,0.D0)
	   DO J = 1, 2*NW
	      CZW(J) = CZW(J)*CWDT(J)
	      CZWN(J)= CZWN(J)*CWDTN(J)
	      CSUM   = CSUM + CZW(J) + CZWN(J)
	   ENDDO
	   IF(AV.EQ.1) THEN
	   ST(I) = REAL(CSUM)
	   ELSE
	   ST(I) = IMAG(CSUM)
	   ENDIF
	ENDDO

	DEALLOCATE (CZW,CWDT,CZWN,CWDTN)
	DEALLOCATE (WCJP,WCJN,YJPS,YJNS)
	DEALLOCATE (AUXP,AUXN,YJP,YJN)
	DEALLOCATE (AUXPS,AUXNS,FTNN)

	END SUBROUTINE ASSEMBLMN
      SUBROUTINE ASSEMBLMNV(NW,WN,PROF,FTN,BN,BP,AN,WCJ,FTJ,YJ,DW,DT,NST
     *                      EPS,ST,Z,AV)
C----------------------------------------------------------------------
C
C     ASSEMBLY FOR 1D IFFT
C     PAPER: 2010 Agarwal & Manuel
C
C       PARAMETROS:
C               INPUT:          
C                  NW     - NUMERO DE FREQUENCIAS
C                  WN     - FREQUENCIAS DISCRETAS
C				 FTN    - FASES ALEATORIAS
C				 BN,BP  - TRANSFER FUNCTIONS
C                  AN     - AMPLITUDES DOS HARMONICOS
C			  OUTPUT:
C				 WCJ    - VETOR DE FREQUENCIAS CONDENSADO
C				 FTJ    - VETOR DE FASES ALEATÓRIAS CONDENSADO
C				 YJ     - VETOR DE AMPLITUDES CONDENSADO
C
C----------------------------------------------------------------------

	IMPLICIT REAL*8 (A-H,O-Z)
	DOUBLEPRECISION WN(NW),FTN(NW),BN(NW,NW),BP(NW,NW),AN(NW)
	DOUBLEPRECISION ST(NSTEPS,FLOOR(PROF))

	DOUBLEPRECISION,DIMENSION(:),ALLOCATABLE::SOMA
	DOUBLEPRECISION,DIMENSION(:),ALLOCATABLE::PERFI
	DOUBLEPRECISION,DIMENSION(:,:),ALLOCATABLE::PERFIN,PERFIP
	COMPLEX*16,ALLOCATABLE,DIMENSION(:)::CSUM
	COMPLEX*16, ALLOCATABLE,DIMENSION(:) :: CZW,CWDT,CZWN,CWDTN
	DOUBLEPRECISION,DIMENSION(:),ALLOCATABLE::WCJP,WCJN,YJPS,YJNS
	DOUBLEPRECISION,DIMENSION(:),ALLOCATABLE::AUXP,AUXN,YJP,YJN
	DOUBLEPRECISION,DIMENSION(:),ALLOCATABLE::AUXPS,AUXNS,FTNN
	INTEGER Z,AV


	ALLOCATE (SOMA(FLOOR(PROF)))
	ALLOCATE (PERFI(FLOOR(PROF)))
	ALLOCATE (PERFIN(2*NW+1,FLOOR(PROF)),PERFIP(2*NW+1,FLOOR(PROF)))
	ALLOCATE (CSUM(FLOOR(PROF)))
	ALLOCATE(CZW(2*NW),CWDT(2*NW),CZWN(2*NW),CWDTN(2*NW))
	ALLOCATE(WCJP(2*NW),WCJN(2*NW),YJPS(2*NW),YJNS(2*NW))
	ALLOCATE(AUXP(2*NW),AUXN(2*NW),YJP(2*NW), YJN(2*NW))
	ALLOCATE(AUXPS(2*NW),AUXNS(2*NW),FTNN(NW))                         

C
C	ZERA VETORES
C
	CSUM=(0.D0);CZW=(0.D0);CWDT=(0.D0)
      CZWN=(0.D0);CWDTN=(0.D0)
	WCJP=0.D0;WCJN=0.D0;YJPS=0.D0;YJNS=0.D0
	WCJ=0.D0;FTJ=0.D0;YJ=0.D0;AUXP=0.D0;AUXN=0.D0;YJP=0.D0;YJN=0.D0
	AUXPS=0.D0;AUXNS=0.D0;ST=0.D0

	PI = DACOS(-1.0D0)
C
C	TERMOS POSITIVOS

	DO M = 1,NW
	AUXP=0;AUXPS=0
	J=0
	  DO N = 1,NW
		J=M+N
		AUXP(J) = -AN(M)*AN(N)*BP(M,N)*DCOS(FTN(M)+FTN(N))*
     *              (WN(M)+WN(N))**Z
	    AUXPS(J)= -AN(M)*AN(N)*BP(M,N)*DSIN(FTN(M)+FTN(N))*
     *              (WN(M)+WN(N))**Z
	  ENDDO
	    DO I=1,2*NW
		YJP(I) = YJP(I) + AUXP(I)
		YJPS(I)= YJPS(I)+ AUXPS(I)
	    ENDDO
	ENDDO

C
C	TERMOS NEGATIVOS
C
	DO M = 1,NW
	AUXN=0;AUXNS=0
	J=0
	  DO N = 1,NW
		IF(N.EQ.M) THEN
	    ELSE
		J=ABS(M-N)
	      IF(M.GT.N) THEN
		  FTNN(J)=(FTN(M)-FTN(N) - (PI/2.D0)*(2-Z))
	      ELSE
		  FTNN(J)=-(FTN(M)-FTN(N) - (PI/2.D0)*(2-Z))
		  ENDIF
		  AUXN(J) =-AN(M)*AN(N)*BN(M,N)*DCOS(FTNN(J))*
     *              ((WN(M)-WN(N))**Z)+AUXN(J)
		  AUXNS(J)=-AN(M)*AN(N)*BN(M,N)*DSIN(FTNN(J))*
     *              ((WN(M)-WN(N))**Z)+AUXNS(J)
	    ENDIF
	  ENDDO
	    DO I=1,NW
		YJN(I) = YJN(I) + AUXN(I)
		YJNS(I)= YJNS(I)+ AUXNS(I)
	    ENDDO
	ENDDO

C
C	PARA A FREQUENCIA E FASE POSITIVAS
C
	DO M=1,NW
	J=0
	  DO N=1,NW
	    J=M+N
          WCJP(J) = WN(M)+WN(N)
	      CALL PERFIL(WCJP(J),PROF,PERFI)
            DO K=1,FLOOR(PROF)
		  PERFIP(J,K)=PERFI(K)
	   	  ENDDO
		IF(N.EQ.M) THEN
	    ELSE
		J=ABS(M-N)
	      IF(M.GT.N) THEN
		  WCJN(J) = (WN(M)-WN(N))
	        CALL PERFIL(WCJN(J),PROF,PERFI)
              DO K=1,FLOOR(PROF)
			PERFIN(J,K)=PERFI(K)
	        ENDDO
		  ELSE
		  WCJN(J) =-(WN(M)-WN(N))
	        CALL PERFIL(WCJN(J),PROF,PERFI)
              DO K=1,FLOOR(PROF)
			PERFIN(J,K)=PERFI(K)
	        ENDDO
		  ENDIF
		ENDIF      
	  ENDDO
	ENDDO
C
C	GERADOR DE IFFT PARA CADA TERMO POS. E NEG.
C
	SOMA=0.D0
      DO J = 1, 2*NW
	   RRE = DCOS(WCJP(J)*DT)
	   RIM = DSIN(WCJP(J)*DT)
	   CWDT(J) = DCMPLX(RRE,RIM)
	   RRE = YJP(J)
	   RIM = YJPS(J)
	   CZW(J) = DCMPLX(RRE,RIM)
	     DO K=1,FLOOR(PROF)
	     SOMA(K)=SOMA(K)+RRE*PERFIP(J,K)
           ENDDO
	ENDDO
	
	DO K=1,FLOOR(PROF)
      ST(1,K) = SOMA(K)*PERFIP(J,K)
	ENDDO

	SOMA=0.D0
      DO J = 1, NW

	CALL DRNUN(1,FA)
	   RRE = DCOS(WCJN(J)*DT)
	   RIM = DSIN(WCJN(J)*DT)
	   CWDTN(J) = DCMPLX(RRE,RIM)
	   RRE = YJN(J)
	   RIM = YJNS(J)
	   CZWN(J) = DCMPLX(RRE,RIM)
	     DO K=1,FLOOR(PROF)
  	     SOMA(K)=SOMA(K)+RRE*PERFIN(J,K)
	     ENDDO
	ENDDO

	DO K=1,FLOOR(PROF)
      ST(1,K) = ST(1,K)+SOMA(K)*PERFIN(J,K)
	ENDDO


C----------------------------------------

      DO I = 2, NSTEPS
	   CSUM = (0.D0)
	   DO J = 1, 2*NW
	      CZW(J) = CZW(J)*CWDT(J)
	      CZWN(J)= CZWN(J)*CWDTN(J)
			DO K=1,FLOOR(PROF)	  
	        CSUM(K)= CSUM(K)+CZW(J)*PERFIP(J,K)+CZWN(J)*PERFIN(J,K)
	        ENDDO
	   ENDDO
	   DO K=1,FLOOR(PROF)
	   IF(AV.EQ.1) THEN
	   ST(I,K) = REAL(CSUM(K))
	   ELSE
	   ST(I,K) = IMAG(CSUM(K))
	   ENDIF
	   ENDDO
	ENDDO



	DEALLOCATE (SOMA)
	DEALLOCATE (PERFI)
	DEALLOCATE (PERFIN,PERFIP)
	DEALLOCATE (CSUM)

	DEALLOCATE (CZW,CWDT,CZWN,CWDTN)
	DEALLOCATE (WCJP,WCJN,YJPS,YJNS)
	DEALLOCATE (AUXP,AUXN,YJP,YJN)
	DEALLOCATE (AUXPS,AUXNS,FTNN)

	END SUBROUTINE ASSEMBLMNV
C----------------------------------------------------------------------
      SUBROUTINE ATUALIZA (NEL,NNC,GLN,NINC,NGL,FA,QX,QY,FP,NNO)                      
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
 	IMPLICIT NONE
	INTEGER NEL,NNC,GLN,NINC,NGL,I,J,K,NNO
      REAL*8 FA(NNO,GLN),QX(NEL),QY(NEL),FP(NEL)

* ATUALIZA OS ESFORÇOS NOS ELEMENTOS
	DO J=1,NEL
	QX(J)=QX(J)+QX(J)/NINC
	QY(J)=QY(J)+QY(J)/NINC
	FP(J)=FP(J)+FP(J)/NINC
	END DO

* ATUALIZA OS ESFORÇOS NODAIS
      DO J=1,NNC
	  DO K=1,GLN
	  FA(J,K)=FA(J,K)/NINC
	  END DO
	END DO

      WRITE(2,*)
      WRITE(2,*)'------------------------------------------------------
     &------------------------'

      END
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
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++                   
      SUBROUTINE BLRMRK (FIN,TEMP79)                                                         
C                                                                               
      IMPLICIT REAL*8 (A-H,O-Z)                                                 
C                                                                               
C*======================================================================        
C                                                                               
C  ELIMINA OS COMENTARIOS DO ARQUIVOS DE DADOS                                  
C                                                                               
C     CHAMADA POR :                                                             
C                                                                               
C     CODIFICADA POR : RICARDO PADILHA                                          
C                                                                               
C-----ALTERACAO ALEXANDRE (20/3/89)                                             
C     . LEITURA DE COMENTARIOS ANTES DO TITULO DA ANALISE                       
C                                                                               
C                                                                               
C*======================================================================        
C                                                                                                                                                           
      CHARACTER    LINHA*132
	INTEGER      TEMP79,FIN                                                   
C
      REWIND FIN
      REWIND (TEMP79)                                                              
C                                                                               
C-----LEITURA DOS COMENTARIOS SOBRE A ANALISE                                   
C                                                                                                                                                             
100   READ (FIN,200,END=1000) LINHA                                             
200      FORMAT(A132)                                                            
C                                                                               
         IF ( LINHA(1:1) .NE. '$' ) WRITE (TEMP79,200) LINHA                     
      GO TO 100                                                                 
1000  CONTINUE                                                                  
      REWIND FIN                                                                
      REWIND TEMP79                                                              
C                                                                               
C      IAUX  = FIN                                                               
C      FIN   = TEMP79                                                             
C      TEMP79 = IAUX                                                              
C                                                                              
      RETURN                                                                    
      END                                                                       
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
	SUBROUTINE DESVIOP (N,V,DP)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     DESVIOP: CALCULA O DESVIO PADRAO DE UM CONJUNTO DE PONTOS
C     AUTOR: SAGRILO (12/05/98)
C
C     PARAMETROS:
C
C                N  - No. DE PONTOS
C                V  - VETOR COM OS N PONTOS
C                DP - DESVIO PADRAO
C
C----------------------------------------------------------------------
	DIMENSION V(1)
C
C-----REMOVE OS ZEROS DO CÁLCULO
      M=N
	DO I = 1, N
	   IF (V(I).EQ.0.D0) THEN
	   M=M-1
         ENDIF
	ENDDO
C--------------------------------

	X = 0.0D0
	X2= 0.0D0
	DO I = 1, N
	   X = X + V(I)
	   X2= X2 + V(I)*V(I)
	ENDDO
	XN  = DFLOAT(M)
	XN1 = DFLOAT(M-1)
	XM = X/XN
	X2 = X2/XN
	AUX = (XN/XN1)*(X2-XM*XM)
	IF (AUX.LT.0.D0) AUX = 0.D0
	IF (AUX.GE.0) THEN; DP = DSQRT(AUX)
	ELSE DP=0; ENDIF
C
	RETURN
	END
      SUBROUTINE DNORM (N, Y, R, PDFN)
C-----------------------------------------------------------------
C
C      dnorm : rotina para calculo da funcao densidade de probab.
c              de uma normal padrao correlacionada
C
C      autor : luis sagrillo ( 10/04 /06)
C
C      entrada :
C                n - dimensao (ate 3)
c                y - ponto de interesse
C                r - matriz de correlacao
C
C      saida   :
C                pdfn - funcao cumulativa
C
C-----------------------------------------------------------------
      IMPLICIT REAL*8 (A-H,O-Z)
	DIMENSION R(N,N), Y(N)
C
      ALLOCATABLE RI(:,:)
	ALLOCATE (RI(N,N))
C
      PI = DACOS(-1.D0)
C
      IF (N.EQ.1) THEN
	   YY = Y(1)
	   PDFN = (1.D0/DSQRT(2.D0*PI))*DEXP(-YY*YY/2.D0)
	ENDIF
C	   
      IF (N.EQ.2) THEN
	   DET = 1.D0 - R(1,2)*R(2,1)
	   RI(1,1) = 1.D0/DET
	   RI(2,2) = 1.D0/DET
	   RI(1,2) = -R(1,2)/DET
	   RI(2,1) = -R(2,1)/DET
	   AUX2 = 0.0
	   DO I = 1, N
	      DO J = 1, N
	         AUX2 = AUX2 + Y(I)*RI(I,J)*Y(J)
            ENDDO
         ENDDO
	   AUX = 2.D0*PI*DSQRT(DET)	   
	   PDFN = (1.D0/AUX)*DEXP(-AUX2/2.D0)
	ENDIF
C
      IF (N.EQ.3) THEN
	   DET = 1.D0 - R(2,3)*R(3,2) - R(2,1)*R(1,2) + 
     *         R(2,1)*R(1,3)*R(3,2) + R(3,1)*R(2,3)*R(1,2) -
     *         R(3,1)*R(1,3)
	   RI(1,1) = (1.D0-(R(2,3)*R(3,2)))/DET
	   RI(2,2) = (1.D0-(R(1,3)*R(3,1)))/DET
	   RI(3,3) = (1.D0-(R(1,2)*R(2,1)))/DET
	   RI(1,2) = (R(2,3)*R(3,1) - R(2,1))/DET
	   RI(2,1) =  RI(1,2)
	   RI(1,3) = (R(2,3)*R(1,2) - R(1,3))/DET
	   RI(3,1) = RI(1,3)
	   RI(2,3) = (R(1,3)*R(1,2) - R(2,3))/DET
	   RI(3,2) = RI(2,3)
	   AUX2 = 0.0
	   DO I = 1, N
	      DO J = 1, N
	         AUX2 = AUX2 + Y(I)*RI(I,J)*Y(J)
            ENDDO
         ENDDO
	   AUX = ((2.D0*PI)**(3.D0/2.D0))*DSQRT(DET)	   
	   PDFN = (1.D0/AUX)*DEXP(-AUX2/2.D0)
	ENDIF
      DEALLOCATE (RI)
      RETURN
      END
************************************************************************
*   LEITURA E IMPRESSÃO DOS DADOS DOS ELEMENTOS (NÓS, A, IZ E CARGAS)  *
************************************************************************
* VARIÁVEIS LOCAIS:                                                    *
*  N....... NÚMERO DO N-ÉSIMO ELEMENTO CONSIDERADO                     *
*  I,J..... CONTADORES                                                 *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE ELEMENTOS (NEL,E,A,IZ,FP,NO,TE,G,NGL,QX,QY,NELT,NELP,
     &                      NELM,KX,KY,KZ,ME,NMV)
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
      IMPLICIT NONE
      INTEGER I,J,NEL,NELP,NELT,NELM,NO(2,NEL),TE(NEL),G(NEL,6),NGL,N
	INTEGER NMV
	REAL*8 E(NEL),A(NEL),IZ(NEL),FP(NEL),QX(NEL),QY(NEL)
	REAL*8 KX(NEL),KY(NEL),KZ(NEL),ME(NEL)

* LER E IMPRIMIR ELEMENTOS DE PÓRTICO
	WRITE (2,20)
   20 FORMAT(//'ELEMENTOS DE PÓRTICO:'//
     &     'ELEM. NÓ1 NÓ2'4X'E'10X'A'10X'I'10X'FP'8X'QX'8X'QY'8X'ME'/)
      READ (1,*) NELP
      DO I=1,NELP
        READ  (1,* ) N,NO(1,N),NO(2,N),E(N),A(N),IZ(N),FP(N),QX(N),QY(N)
     &               ,ME(N)
        WRITE (2,30) N,NO(1,N),NO(2,N),E(N),A(N),IZ(N),FP(N),QX(N),QY(N)
     &               ,ME(N)
   30   FORMAT(I3,I5,I4,3E11.3,2X,4G10.3)
	  TE(N)=1
      END DO

* LER E IMPRIMIR ELEMENTOS DE TRELIÇA
      READ (1,*) NELT
      IF (NELT.NE.0)WRITE (2,35)
   35 FORMAT(//'ELEMENTOS DE TRELIÇA:'//
     &       5X'ELEM.'3X'NÓ 1'2X'NÓ 2'8X'E'14X'A'14X'FP'14X'ME'/)
      DO I=1,NELT
        READ  (1,* ) N,NO(1,N),NO(2,N),E(N),A(N),FP(N),ME(N)
        WRITE (2,45) N,NO(1,N),NO(2,N),E(N),A(N),FP(N),ME(N)
   45   FORMAT(2X,I5,4X,I5,1X,I5,4G15.5)
	  TE(N)=2
      END DO

* LER E IMPRIMIR ELEMENTOS DE MOLA LINEAR
      READ (1,*) NELM
      IF (NELM.NE.0)WRITE (2,55)
   55 FORMAT(//'ELEMENTOS DE MOLA:'//
     &       3X'MOLA.'6X'NÓ 1'6X'NÓ 2'9X'KX'13X'KY'13X'KZ'/)
      DO I=1,NELM
        READ  (1,* ) N,NO(1,N),NO(2,N),KX(I),KY(I),KZ(I)
        WRITE (2,65) N,NO(1,N),NO(2,N),KX(I),KY(I),KZ(I)
   65   FORMAT(2X,I5,5X,I5,5X,I5,2X,3G15.5)
	  TE(N)=3
      END DO

* LER E IMPRIMIR QUANTIDADE DE MODOS DE VIBRAÇAO
      READ (1,*) NMV

*FORMAR MATRIZ G - NUMERAÇÃO DOS GRAUS DE LIBERDADE DOS ELEMENTOS
      DO N=1,NEL
   	  DO I=1,3
	    G(N,I  )=3*(NO(1,N)-1)+I
          G(N,I+3)=3*(NO(2,N)-1)+I
        END DO
	END DO 
	END
      subroutine errf ( x , y )
      implicit double precision (a-h,o-z)
c-----------------------------------------------------------------------
c     errf - calculo do valor da funcao dist. normal padrao
c
c     parametros :
c                  x - ponto a funcao vai ser calculada
c                  y - valor da funcao no ponto x
c
c     autor : sagrilo (09/04/92)
c
c-----------------------------------------------------------------------
c
      pi = acos(-1.0)
      z  = sqrt ( 2*pi )
      y  = dexp ( -.50 * x * x ) / z
c
      return
      end
************************************************************************
*         CÁLCULO E IMPRESSÃO DOS ESFORÇOS E REAÇÕES DE APOIO          *
************************************************************************
* VARIÁVEIS LOCAIS:                                                    *
*  N....... NÚMERO DO N-ÉSIMO ELEMENTO CONSIDERADO                     *
*  I,J..... CONTADORES                                                 *
*  P(I,J).. POSIÇÃO (NÚMERO) DO G.L. GLOBAL DO NÓ I DIREÇÃO J (FUNÇÃO) *
*  R....... MATRIZ DE ROTAÇÃO DO ELEMENTO                              *
*  SR...... MATRIZ DO ELEMENTO RESULTANTE DO PRODUTO [S].[R]           *
*  L....... COMPRIMENTO DE UM ELEMENTO                                 *
*  CX,CY... COSSENOS DIRETORES DA DIREÇÃO DE UM ELEMENTO               *
*  RA...... VETOR DE REAÇÕES DE APOIO = [SG].{U} - {F}                 *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE ESFORCOS (X,Y,E,A,IZ,U,NO,NV,TE,IV,NNV,NEL,NGL,G,
     &                     NNO,FP,QX,QY,NELT,NELP,T,SG1)                      
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
      IMPLICIT NONE
      INTEGER I,J,NGL,NNO,NNV,NEL,P,NV(NNO),NO(2,NEL),N,G(NEL,6),
     &        TE(NEL),IV(NNO,3),NELT,NELP,AA
	REAL*8 X(NNO),Y(NNO),E(NEL),A(NEL),SG(NGL,NGL),U(NGL),L,CX,CY,
     &       IZ(NEL),R(6,6),SR(6,6),ESF(6,NEL),FP(NEL),QX(NEL),QY(NEL)
      REAL*8 ME(NEL),MR(6,6),T,SG1(NGL,NGL),U1(6)

	P(I,J)=3*(I-1)+J 
      REAL*8,ALLOCATABLE::RA(:)
	ALLOCATE (RA(NGL))
	RA=0.D0

* CALCULAR ESFORÇOS {ESF}=[S].[R].{UE}
      ESF=0.
      DO N=1,NEL
	  SELECT CASE (TE(N))  
        CASE (1) 
          CALL PORT2D (SR,R,X,Y,E(N),A(N),IZ(N),NO,N,L,CX,CY,NNO,NEL,
     &                  ME(N),MR)
          ESF(1,N)=ESF(1,N)-QX(N)*L/2
          ESF(2,N)=ESF(2,N)-QY(N)*L/2
          ESF(3,N)=ESF(3,N)-QY(N)*L**2/12
          ESF(4,N)=ESF(4,N)-QX(N)*L/2
          ESF(5,N)=ESF(5,N)-QY(N)*L/2
          ESF(6,N)=ESF(6,N)+QY(N)*L**2/12
        CASE (2) 
          CALL TREL2D (SR,R,X,Y,E(N),A(N),NO,N,CX,CY,NNO,NEL,ME(N),MR)
	  END SELECT
	  ESF(1,N)=ESF(1,N)-FP(N)
	  ESF(4,N)=ESF(4,N)+FP(N)
	  DO I=1,6
          DO J=1,6
            ESF(I,N) = ESF(I,N) + SR(I,J)*U(G(N,J))
          END DO
	  END DO
	END DO

* IMPRIMIR ESFORÇOS NOS ELEMENTOS DE PÓRTICO
      IF (NELP/=0) WRITE (9,11) T
   11 FORMAT(//'ESFORÇOS TOTAIS NOS ELEMENTOS DE PÓRTICO NO TEMPO '
     &       ,F10.3,' :'//4X,'ELEM.'5X'NÓ'8X'N'14X'Q'14X'M'/)
	DO N=1,NEL
        IF (TE(N)==1) WRITE (9,21) N,NO(1,N),(ESF(I,N),I=1,3),
     &                               NO(2,N),(ESF(I,N),I=4,6)
   21   FORMAT(2X,I5,4X,I5,3(G15.5),/,11X,I5,3(G15.5),/)
      END DO      

* IMPRIMIR ESFORÇOS NOS ELEMENTOS DE TRELIÇA
      IF (NELT/=0) WRITE (9,25) T
   25 FORMAT(//'ESFORÇOS NO ELEMENTOS DE TRELIÇA: ( TRAÇÃO + ) NO TEMPO
     &        ',F10.3,' :'//4X,'ELEM.'10X'N'/)
	DO N=1,NEL
        IF (TE(N)==2) WRITE (9,35) N,ESF(4,N)
   35   FORMAT(2X,I5,4X,G15.5)
      END DO

* CALCULAR E IMPRIMIR REAÇÕES DE APOIO 
      DO I=1,NGL
        DO J=1,NGL
          RA(I)=RA(I)+SG1(I,J)*U(J)
        END DO
	END DO	

* IMPRIMIR REAÇOES DE APOIO
      WRITE (9,41) T
   41 FORMAT(//'REAÇÕES DE APOIO NO TEMPO ',F10.3,' :'//5X'NÓ'
     &      7X'RX'13X'RY'13X'MZ'/)
	DO I=1,NNV
        WRITE(9,56) NV(I),(IV(NV(I),J)*RA(P(NV(I),J)),J=1,3)
   56   FORMAT(2X,I5,3(G15.5))
 	END DO

	END

************************************************************************
*                   GERAÇÃO ON-TIME DAS FORÇAS                         *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE FORCA (PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VEL,XKM,AREA,FF,
     *                  ACEL,VST,AST,INT,VEC,VFMOD,NNO,NMV,NGL,DT,NSTEP,
     *                  FNOD,VCOR,WIND,ITW,AREAW,Y)

*-----------------------------------------------------------------------
	IMPLICIT NONE
      CHARACTER*1     AGFSN
	INTEGER         NGL,I,J,K,L,AUX,NMV,NNO,INT,NSTEP,IT,ITW
	REAL*8 PROF,AREAW,VCOR,DT,AGF,XKD,DIAM,XKM,AREA,CS
	REAL*8 VFMOD(NMV),VEC(NGL,NGL),ELEV(NSTEP),VST(NGL)
	REAL*8 FF(NGL),FNOD(NGL),Y(NNO),VEL(NSTEP,2*FLOOR(PROF))
	REAL*8 ACEL(NSTEP,2*FLOOR(PROF)),AST(NGL),WIND(NSTEP)

	REAL*8,ALLOCATABLE::NZETA(:),NZETAW(:),VEC1(:,:)
	REAL*8,ALLOCATABLE::EXC(:),VSTAUX(:),ASTAUX(:)

	ALLOCATE(NZETA(NNO),NZETAW(NNO),VEC1(NGL,NGL))
	ALLOCATE(EXC(NNO),VSTAUX(NGL),ASTAUX(NGL))

C-----------------------------------

	NZETA= 0.D0
	NZETAW=0.D0
	EXC  = 0.D0
	FF   = 0.D0
	VEC1 =(0.D0,0.D0)
	VSTAUX=0.D0;ASTAUX=0.D0

* OBTÉM A TRANSPOSTA DA MATRIZ DE MODOS
      DO I = 1,NGL
	  DO J = 1,NGL
	    VEC1(I,J)=VEC(J,I)
	  END DO
	END DO

C-----PASSA OS VETORES VELOCIDADE E ACELERAÇÃO PARA AS DIREÇÕES CORRETAS
      DO I = 1,NNO
	    VSTAUX(3*I-2)=VST(3*(NNO+1-I)-2)
	    VSTAUX(3*I-1)=VST(3*(NNO+1-I)-1)
	    VSTAUX(3*I-0)=VST(3*(NNO+1-I)-0)
	    ASTAUX(3*I-2)=AST(3*(NNO+1-I)-2)
	    ASTAUX(3*I-1)=AST(3*(NNO+1-I)-1)
	    ASTAUX(3*I-0)=AST(3*(NNO+1-I)-0)
	END DO
	
	VST=0.D0;AST=0.D0
      DO I = 1,NGL
	    VST(I)=VSTAUX(I)
	    AST(I)=ASTAUX(I)
	END DO

C-----EQUAÇÃO DE MORISON COM TERMOS LINEARES OU NÃO-LINEARES
C-------CALCULA A CADA METRO (NÃO POSSIBILITA DIVISÃO MENOR)
	NZETA=0.D0
	DO I =1,NNO;VEL(1,I)=0.D0;ENDDO
	DO I =1,NNO;ACEL(1,I)=0.D0;ENDDO
	DO I = 1,NNO
	    IF (IT.EQ.2) THEN
	NZETA(I)=0.5*XKD*DIAM*1.030*(VEL(INT,I)+VCOR)*DABS(VEL(INT,I)+VCOR
     *         )+ XKM*AREA*1.030*ACEL(INT,I)
          ELSE IF (IT.EQ.3) THEN
	NZETA(I)=0.5*XKD*DIAM*1.030*(VEL(INT,I)-VST(3*I-2)+VCOR)*DABS(VEL(
     *         INT,I)-VST(3*I-2)+VCOR) + XKM*AREA*1.030*ACEL(INT,I) - (X
     *         KM-1)*AREA*1.030*AST(3*I-2)
		ENDIF
	ENDDO

C-----CALCULA A FORÇA DE VENTO PROPORCIONAL A VELOCIDADE AO QUADRADO (ÁREA DE OBSTRUÇÃO)
C--------UTILIZANDO ÁREA DE OBSTRUÇÃO DE CS = 0.5 PARA PÁS DO ROTOR E ESTRUTURA
C--------VELOCIDADE PROPORCIONAL A 1/8 ZREF=10M (NA EQ. 2 x 1/8 = 0.25)
C--------UTILIZA O NÓ MAIS EXTREMO PARA INTRODUÇÃO DA FORÇA NO ROTOR
	CS=0.5
	    IF (ITW.EQ.1) THEN
		NZETAW(NNO)=0.000634*CS*AREAW*WIND(INT)*WIND(INT)*((NNO-
     *                  PROF)/10)**0.25
          ENDIF
		IF (ITW.EQ.2) THEN
			NZETAW(NNO) = 0.000634*CS*AREAW*(WIND(INT)*((NNO-PROF)
     *                        /10)**0.125-VST(1))*(WIND(INT)*((
     *                        NNO-PROF)/10)**0.125-VST(1))
		ENDIF
C-----FALTA CORRIGIR ESSA PARTE
	    IF (IT.EQ.3) THEN
	      DO I = 1,NNO
		  NZETAW(I)=0.000634*CS*DIAM*WIND(INT)*WIND(INT)*((I-PROF)/10)
     *                **0.25
	      IF(I.LT.PROF)THEN;NZETAW(I)=0;ENDIF
	      ENDDO
		NZETAW(NNO)=0.000634*CS*AREAW*WIND(INT)*WIND(INT)*((NNO-
     *                  PROF)/10)**0.25
	    ENDIF
	    IF (IT.EQ.4) THEN
	      DO I = 1,NNO
		  NZETAW(I)=0.000634*CS*DIAM*(WIND(INT)*((I-PROF)/10)**0.125
     *                -VST(3*I-2))*(WIND(INT)*((I-PROF)/10)**0.125
     *                -VST(3*I-2))
	      IF(I.LT.PROF)THEN;NZETAW(I)=0;ENDIF
	      ENDDO
			NZETAW(NNO) = 0.000634*CS*AREAW*(WIND(INT)*((NNO-PROF)
     *                        /10)**0.125-VST(1))*(WIND(INT)*((
     *                        NNO-PROF)/10)**0.125-VST(1))
	    ENDIF

C-----GERANDO OS ESFORÇOS DE ONDA (LINEAR OU NÃO-LINEAR)
	IF (INT.LT.1) THEN
	    DO I=1,NNO
	      IF (AGFSN.EQ.'S') THEN
	         IF (FLOOR(PROF)+ELEV(INT)-I+2.GT.0) THEN
C---------------FATOR DE 1% NA PRIMEIRA CARGA QUE É MAJORADA POR PRINÍPIO
	        IF(AGF.EQ.0) THEN;WRITE(*,*)'AGF NULO CORRIGIR';STOP;ENDIF
			  EXC(I) = 0.01*NZETA(I)*DT/AGF
		     ELSE
	        IF(AGF.EQ.0) THEN;WRITE(*,*)'AGF NULO CORRIGIR';STOP;ENDIF
			 EXC(I) = 0.01*NZETAW(I)*DT/AGF
		     ENDIF
		  ELSE
	       IF (FLOOR(PROF)+ELEV(INT)-I+2.GT.0) THEN
		   EXC(I) = 0.5*NZETA(I)
	       ELSE
             EXC(I) = 0.5*NZETAW(I)
             ENDIF
		  ENDIF
		ENDDO
	ENDIF

	IF (INT.GT.1) THEN
	    DO I=1,NNO
	      IF (AGFSN.EQ.'S') THEN
			 IF ((INT-1)*DT.LT.AGF) THEN
	           IF (FLOOR(PROF)+ELEV(INT)-I+2.GT.0) THEN
	        IF(AGF.EQ.0) THEN;WRITE(*,*)'AGF NULO CORRIGIR';STOP;ENDIF
			   EXC(I) = NZETA(I)*INT*DT/AGF
                 ELSE
	        IF(AGF.EQ.0) THEN;WRITE(*,*)'AGF NULO CORRIGIR';STOP;ENDIF
			   EXC(I) = NZETAW(I)*INT*DT/AGF
			   ENDIF
	         ELSE
			 GOTO 280
  			 ENDIF			   	  
		  ELSE
  280		    IF (FLOOR(PROF)+ELEV(INT)-I+2.GT.0) THEN
  			EXC(I) = NZETA(I)
	        ELSE
			EXC(I) = NZETAW(I)
	        ENDIF
		  ENDIF
		ENDDO
	ENDIF

	FF=0.D0
* OBTENÇÃO DOS VETORES DE CARREGAMENTOS
      DO I = 1,NNO
	  AUX=3*I
	  FF(AUX-2)=EXC(I) + FNOD(AUX-2)
	  FF(AUX-1)=0.D0   + FNOD(AUX-1)
	  FF(AUX)  =0.D0   + FNOD(AUX)
      ENDDO
	EXC=0.D0
	NZETA=0.D0;NZETAW=0.D0

	VFMOD=0.D0
* OBTENÇÃO DOS VETORES DE CARREGAMENTO MODAL
	  DO I = 1,NMV
	    DO J = 1,NGL
		    VFMOD(I) = VFMOD(I) + VEC1(I,J)*FF(J)
		END DO
	  END DO

	DEALLOCATE(NZETA,NZETAW,VEC1)
	DEALLOCATE(EXC,VSTAUX,ASTAUX)

      RETURN
      END
C************************************************************************
*    SOLUÇÃO DO SISTEMA [SG].{U}={F} E IMPRESSÃO DOS DESLOCAMENTOS     *
************************************************************************
* VARIÁVEIS LOCAIS:                                                    *
*  N....... NÚMERO DO N-ÉSIMO ELEMENTO CONSIDERADO                     *
*  I,J,K... CONTADORES                                                 *
*  P(I,J).. POSIÇÃO (NÚMERO) DO G.L. GLOBAL DO NÓ I DIREÇÃO J (FUNÇÃO) *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE GAUSS (SG,U,F,NGL,NNO,NEL,GLN,X,Y,NINC)
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
	IMPLICIT NONE
      INTEGER I,J,K,NNO,NGL,P,N,NEL,GLN,NINC,A
	REAL(8) SG(NGL,NGL),F(NGL),U(NGL),X(NNO),Y(NNO)
	P(I,J)=3*(I-1)+J 

* MÉTODO DE GAUSS
      DO 5 K=2,NGL
      DO 5 I=K,NGL
	F(I)=F(I)-SG(I,K-1)/SG(K-1,K-1)*F(K-1)
      DO 5 J=K,NGL
    5 SG(I,J)=SG(I,J)-SG(I,K-1)/SG(K-1,K-1)*SG(K-1,J)
      U(NGL)=F(NGL)/SG(NGL,NGL)
      DO 10 K=(NGL-1),1,-1
   	U(K)=F(K)
      DO 15 J=K+1,NGL
   15 U(K)=U(K)-SG(K,J)*U(J)
   10 U(K)=U(K)/SG(K,K)

* AUXILIAR PARA NUMERAR AS ITERAÇOES
*      A=A+1

* IMPRIMIR DESLOCAMENTOS
*      WRITE (2,20) A
*   20 FORMAT(//'DESLOCAMENTOS PARCIAIS DA ITERACAO',I3,' :'//5X'NÓ'8X'
*     &DESL.X'9X'DESL.Y'9X'ROT.Z'/) 
*      DO I=1,NNO
*        WRITE (2,30) I,(U(P(I,J)),J=1,GLN)
*   30   FORMAT(2X,I5,3(F15.9))
*      END DO

* ATUALIZA AS COORDENADAS DOS NÓS
*      WRITE(2,35) A
*   35 FORMAT(//'POSIÇAO DOS NÓS ESTRUTURAIS ATÉ A ITERAÇAO ',I3,' :'
*     &       //5X'NÓ'9X'POS.X'10X'POS.Y'/)
*      DO I=1,NNO
*	X(I)=X(I)+U(P(I,1))
*	Y(I)=Y(I)+U(P(I,2))
*	WRITE (2,30) I,X(I),Y(I)
*	END DO

      END
      SUBROUTINE GERACMPLX (NW,NSTEPS,WN,FTN,AN,DT,ST,AV)
C
C     USE MSIMSL - removed for gfortran portability
	IMPLICIT REAL*8 (A-H,O-Z)
C---------------------------------------------------------------------
C GERA WAVE - ROTINA PARA GERACAO DA SERIE TEMPORAL DA ELEVACAO DE MAR
C
C       PARAMETROS:
C               INPUT:          
C                  NW     - NUMERO DE FREQUENCIAS
C                  NSTEPS - NUMERO DE STEPS NA GERACAO DA SERIE 
C                  WN     - FREQUENCIAS DISCRETAS
C                  FTN    - FASES ALEATORIAS
C                  AN     - AMPLITUDES DOS HARMONICOS
C                  DT     - INTERVALO DE TEMPO
C                               
C               OUTPUT       
C                  ST   - SERIE TEMPORAL
C
C       AUTOR: FERNANDO LOUREIRO FILHO
C       SUPERVISAO: SAGRILO
C       DATA:18/02/2006
C
C---------------------------------------------------------------------
	DIMENSION WN(NW),FTN(NW),AN(NW)
	COMPLEX*16, ALLOCATABLE,DIMENSION(:) :: CZW, CWDT
	DIMENSION ST(NSTEPS)
	COMPLEX*16 CSUM
	INTEGER AV
C
C    ALOCA OS VETORES
C
	ALLOCATE(CZW(NW),CWDT(NW))
C
C-----GERACAO DA SERIE TEMPORAL ATRAVES DA IFFT.
C
C-----OPERACAO COM COMPLEXOS
C
      SOMA = 0.D0
      DO J = 1, NW
	   RRE = DCOS(WN(J)*DT)
	   RIM = DSIN(WN(J)*DT)
	   CWDT(J) = DCMPLX(RRE,RIM)
	   RRE = AN(J)*DCOS(FTN(J))
	   RIM = AN(J)*DSIN(FTN(J))
	   CZW(J) = DCMPLX(RRE,RIM)
	   SOMA = SOMA + RRE
	ENDDO
C
      ST(1) = SOMA
      DO I = 2, NSTEPS
	   CSUM = (0.D0,0.D0)
	   DO J = 1, NW
	      CZW(J) = CZW(J)*CWDT(J)
	      CSUM   = CSUM + CZW(J)
	   ENDDO
	   IF(AV.EQ.1) THEN
	   ST(I) = REAL(CSUM)
	   ELSE
	   ST(I) = IMAG(CSUM)
	   ENDIF
	ENDDO
C
	DEALLOCATE (CZW, CWDT)
C
      END SUBROUTINE GERACMPLX
   	SUBROUTINE GERACMPLX2 (NW,NSTEPS,WN,FTN,AN,DT,BP,BN,ST,AV)
C
C     USE MSIMSL - removed for gfortran portability
	IMPLICIT REAL*8 (A-H,O-Z)
C---------------------------------------------------------------------
C GERA WAVE - ROTINA PARA GERACAO DA SERIE TEMPORAL DA ELEVACAO DE MAR
C ORDEM 2
C
C       PARAMETROS:
C               INPUT:          
C                  NW     - NUMERO DE FREQUENCIAS
C                  NSTEPS - NUMERO DE STEPS NA GERACAO DA SERIE 
C                  WN     - FREQUENCIAS DISCRETAS
C                  FTN    - FASES ALEATORIAS
C                  AN     - AMPLITUDES DOS HARMONICOS
C                  DT - INTERVALO DE TEMPO
C                               
C               OUTPUT       
C                  ST   - SERIE TEMPORAL
C
C---------------------------------------------------------------------
	DOUBLEPRECISION WN(NW),FTN(NW),AN(NW)
	DOUBLEPRECISION,ALLOCATABLE:: AAN(:,:),AAP(:,:)
      DOUBLEPRECISION BN(NW,NW),BP(NW,NW)
	COMPLEX*16,ALLOCATABLE,DIMENSION(:) :: CZWP(:,:),CWDTP(:,:)
	COMPLEX*16,ALLOCATABLE,DIMENSION(:) :: CZWN(:,:),CWDTN(:,:)
	DOUBLEPRECISION ST(NSTEPS)
	COMPLEX*16 CSUM
	INTEGER AV

	ALLOCATE(CZWP(NW,NW),CWDTP(NW,NW))
	ALLOCATE(CZWN(NW,NW),CWDTN(NW,NW))
	ALLOCATE(AAN(NW,NW),AAP(NW,NW))


C-----GERACAO DA SERIE TEMPORAL ATRAVES DA IFFT.

C
C-----OPERACAO COM COMPLEXOS
C

      SOMA = 0.D0
      DO M = 1, NW
	DO N = 1, NW
	   
	   AAN(M,N)=AN(M)*AN(N)*BN(M,N)
	   AAP(M,N)=AN(M)*AN(N)*BP(M,N)
	   
	   RREP = DCOS((WN(M)+WN(N))*DT)
	   RIMP = DSIN((WN(M)+WN(N))*DT)

	   RREN = DCOS((WN(M)-WN(N))*DT)
	   RIMN = DSIN((WN(M)-WN(N))*DT)
	   
	   CWDTP(M,N) = DCMPLX(RREP,RIMP)
	   
	   CWDTN(M,N) = DCMPLX(RREN,RIMN)
	   
	   RREP = AAP(M,N)*DCOS(FTN(M)+FTN(N))
	   RIMP = AAP(M,N)*DSIN(FTN(M)+FTN(N))
	   
	   RREN = AAN(M,N)*DCOS(FTN(M)-FTN(N))
	   RIMN = AAN(M,N)*DSIN(FTN(M)-FTN(N))

	   CZWP(M,N) = DCMPLX(RREP,RIMP)
	   
	   CZWN(M,N) = DCMPLX(RREN,RIMN)
	   
	   SOMA = SOMA + RREP + RREN
	
	ENDDO
	ENDDO

      ST(1) = SOMA
      DO I = 2, NSTEPS
	   CSUM = (0.D0,0.D0)
	   DO M = 1, NW
	   DO N = 1, NW
	      CZWP(M,N) = CZWP(M,N)*CWDTP(M,N)
	      CZWN(M,N) = CZWN(M,N)*CWDTN(M,N)
		  CSUM   = CSUM + CZWP(M,N) + CZWN(M,N)
	   ENDDO
	   ENDDO
	   IF(AV.EQ.1) THEN
	   ST(I) = REAL(CSUM)
	   ELSE
	   ST(I) = IMAG(CSUM)
	   ENDIF
	ENDDO

	DEALLOCATE (CZWP,CWDTP)
	DEALLOCATE (CZWN,CWDTN)
	DEALLOCATE (AAN,AAP)


      END SUBROUTINE GERACMPLX2
   	SUBROUTINE GERACMPLX2V (NW,NSTEPS,WN,PROF,FTN,AN,DT,BP,BN,ST,Z,AV)
C
C     USE MSIMSL - removed for gfortran portability
	IMPLICIT REAL*8 (A-H,O-Z)
C---------------------------------------------------------------------
C GERA WAVE - ROTINA PARA GERACAO DA SERIE TEMPORAL DA ELEVACAO DE MAR
C ORDEM 2
C
C       PARAMETROS:
C               INPUT:          
C                  NW     - NUMERO DE FREQUENCIAS
C                  NSTEPS - NUMERO DE STEPS NA GERACAO DA SERIE 
C                  WN     - FREQUENCIAS DISCRETAS
C                  FTN    - FASES ALEATORIAS
C                  AN     - AMPLITUDES DOS HARMONICOS
C                  DT - INTERVALO DE TEMPO
C                               
C               OUTPUT       
C                  ST   - SERIE TEMPORAL
C
C---------------------------------------------------------------------
	DOUBLEPRECISION WN(NW),FTN(NW),AN(NW)
	DOUBLEPRECISION,ALLOCATABLE:: AAN(:,:),AAP(:,:)
      DOUBLEPRECISION BN(NW,NW),BP(NW,NW)
	COMPLEX*16,ALLOCATABLE,DIMENSION(:) :: CZWP(:,:),CWDTP(:,:)
	COMPLEX*16,ALLOCATABLE,DIMENSION(:) :: CZWN(:,:),CWDTN(:,:)
	DOUBLEPRECISION ST(NSTEPS,FLOOR(PROF)),SOMA(FLOOR(PROF))
	COMPLEX*16 CSUM(FLOOR(PROF))
	DIMENSION PERFIP(FLOOR(PROF)),PERFIN(FLOOR(PROF))
	INTEGER Z,AV

	ALLOCATE(CZWP(NW,NW),CWDTP(NW,NW))
	ALLOCATE(CZWN(NW,NW),CWDTN(NW,NW))
	ALLOCATE(AAN(NW,NW),AAP(NW,NW))

	PI = DACOS(-1.0D0)

C-----GERACAO DA SERIE TEMPORAL ATRAVES DA IFFT.

C
C-----OPERACAO COM COMPLEXOS
C
      SOMA = 0.D0
      DO M = 1, NW
	DO N = 1, NW
	   
	   AAN(M,N)=-AN(M)*AN(N)*BN(M,N)*(WN(M)-WN(N))**Z
	   AAP(M,N)=-AN(M)*AN(N)*BP(M,N)*(WN(M)+WN(N))**Z
	   
	   RREP = DCOS((WN(M)+WN(N))*DT)
	   RIMP = DSIN((WN(M)+WN(N))*DT)

	   RREN = DCOS((WN(M)-WN(N))*DT)
	   RIMN = DSIN((WN(M)-WN(N))*DT)
	   
	   CWDTP(M,N) = DCMPLX(RREP,RIMP)
	   
	   CWDTN(M,N) = DCMPLX(RREN,RIMN)
	   
	   RREP = AAP(M,N)*DCOS(FTN(M)+FTN(N) - (PI/2.D0)*(2-Z))
	   RIMP = AAP(M,N)*DSIN(FTN(M)+FTN(N) - (PI/2.D0)*(2-Z))
	   
	   RREN = AAN(M,N)*DCOS(FTN(M)-FTN(N) - (PI/2.D0)*(2-Z))
	   RIMN = AAN(M,N)*DSIN(FTN(M)-FTN(N) - (PI/2.D0)*(2-Z))

	   CZWP(M,N) = DCMPLX(RREP,RIMP)

	   CZWN(M,N) = DCMPLX(RREN,RIMN)

C----------------------------------------
C		  GERAÇÃO DOS PERFIS NÃO-LINEARES POR FREQUÊNCIA POSITIVA
		  CALL PERFIL(WN(M)+WN(N),PROF,PERFIP)
C----------------------------------------

C----------------------------------------
C		  GERAÇÃO DOS PERFIS NÃO-LINEARES POR FREQUÊNCIA NEGATIVA
		  IF (ABS(WN(M)-WN(N)).EQ.0.D0) THEN
		  CALL PERFIL(WN(M),PROF,PERFIN)
		  ELSE
		  CALL PERFIL(ABS(WN(M)-WN(N)),PROF,PERFIN)
		  ENDIF
C----------------------------------------

	DO K=1,FLOOR(PROF)
	   SOMA(K) = SOMA(K) + RREP*PERFIP(K) + RREN*PERFIN(K)
	ENDDO

	ENDDO
	ENDDO


	DO K=1,FLOOR(PROF)
      ST(1,K) = SOMA(K)
	ENDDO

      DO I = 2, NSTEPS
	   CSUM = (0.D0,0.D0)
	   DO M = 1, NW
	   DO N = 1, NW
C----------------------------------------
C		  GERAÇÃO DOS PERFIS NÃO-LINEARES POR FREQUÊNCIA POSITIVA E NEGATIVA
		  CALL PERFIL(WN(M)+WN(N),PROF,PERFIP)	
		  IF (ABS(WN(M)-WN(N)).EQ.0.D0) THEN
		  CALL PERFIL(WN(M),PROF,PERFIN)
		  ELSE
		  CALL PERFIL(ABS(WN(M)-WN(N)),PROF,PERFIN)
		  ENDIF
C----------------------------------------
	      CZWP(M,N) = CZWP(M,N)*CWDTP(M,N)
	      CZWN(M,N) = CZWN(M,N)*CWDTN(M,N)
			DO K=1,FLOOR(PROF)	  
		    CSUM(K)=CSUM(K)+CZWP(M,N)*PERFIP(K)+CZWN(M,N)*PERFIN(K)
			ENDDO
	   ENDDO
	   ENDDO

	   DO K=1,FLOOR(PROF)
	   IF(AV.EQ.1) THEN
	   ST(I,K) = REAL(CSUM(K))
	   ELSE
	   ST(I,K) = IMAG(CSUM(K))
	   ENDIF
	   ENDDO

	ENDDO

	DEALLOCATE (CZWP,CWDTP)
	DEALLOCATE (CZWN,CWDTN)
	DEALLOCATE (AAN,AAP)


      END SUBROUTINE GERACMPLX2V
   	SUBROUTINE GERACMPLXV (NW,NSTEPS,WN,PROF,FTN,AN,DT,ST,AV)
C
C     USE MSIMSL - removed for gfortran portability
	IMPLICIT REAL*8 (A-H,O-Z)
C---------------------------------------------------------------------
C GERA WAVE - ROTINA PARA GERACAO DA SERIE TEMPORAL DA VELOCIDADE E ACELERACAO
C
C       PARAMETROS:
C               INPUT:          
C                  NW     - NUMERO DE FREQUENCIAS
C                  NSTEPS - NUMERO DE STEPS NA GERACAO DA SERIE 
C                  WN     - FREQUENCIAS DISCRETAS
C                  FTN    - FASES ALEATORIAS
C                  AN     - AMPLITUDES DOS HARMONICOS
C                  DT     - INTERVALO DE TEMPO
C				 PROF   - PROFUNDIDADE
C                               
C               OUTPUT       
C                  ST   - SERIE TEMPORAL
C
C       AUTOR: FERNANDO LOUREIRO FILHO
C       SUPERVISAO: SAGRILO
C       DATA:18/02/2006
C
C---------------------------------------------------------------------
	DIMENSION WN(NW),FTN(NW),AN(NW)
	COMPLEX*16, ALLOCATABLE,DIMENSION(:) :: CZW, CWDT
	DIMENSION ST(NSTEPS,FLOOR(PROF))
	DIMENSION PERFI(FLOOR(PROF))
	COMPLEX*16 CSUM(FLOOR(PROF))
	INTEGER AV
C
C    ALOCA OS VETORES
C
	ALLOCATE(CZW(NW),CWDT(NW))
	
C-----GERACAO DA SERIE TEMPORAL ATRAVES DA IFFT.
C
C-----OPERACAO COM COMPLEXOS
C
      SOMA = 0.D0
      DO J = 1, NW
	   RRE = DCOS(WN(J)*DT)
	   RIM = DSIN(WN(J)*DT)
	   CWDT(J) = DCMPLX(RRE,RIM)
	   RRE = AN(J)*DCOS(FTN(J))
	   RIM = AN(J)*DSIN(FTN(J))
	   CZW(J) = DCMPLX(RRE,RIM)
	   SOMA = SOMA + RRE
	ENDDO

C----------------------------------------
C		  GERAÇÃO DOS PERFIS NÃO-LINEARES POR FREQUÊNCIA
		  CALL PERFIL(WN(1),PROF,PERFI)
C----------------------------------------
	
	DO K=1,FLOOR(PROF)
      ST(1,K) = SOMA*PERFI(K)
	ENDDO
	
      DO I = 2, NSTEPS
	   CSUM = (0.D0,0.D0)
	   DO J = 1, NW
C----------------------------------------
C		  GERAÇÃO DOS PERFIS NÃO-LINEARES POR FREQUÊNCIA
		  CALL PERFIL(WN(J),PROF,PERFI)
C----------------------------------------
         CZW(J) = CZW(J)*CWDT(J)
	
			DO K=1,FLOOR(PROF)	  
		    CSUM(K)=CSUM(K)+CZW(J)*PERFI(K)
	        ENDDO
		   
	   ENDDO
	   DO K=1,FLOOR(PROF)
	   IF(AV.EQ.1) THEN
	   ST(I,K) = REAL(CSUM(K))
	   ELSE
	   ST(I,K) = IMAG(CSUM(K))
	   ENDIF
	   ENDDO

	ENDDO
C
	DEALLOCATE (CZW, CWDT)
C
      END SUBROUTINE GERACMPLXV
         SUBROUTINE GERAFA ( ISEED, NWAVE, FTN)
C**********************************************************************
C*                                                                    *
C*    SUBROTINA : GERAFA                                              *
C*                                                                    *
C*    OBJETIVO : GERAR FASES ALEATORIAS                               *
C*                                                                    *
C*                                                                    *
C*                                                                    *
C*    CODIFICADO POR :   MARCOS QUEIJA DE SIQUEIRA                    *
C*                       LUIS VOLNEI SAGRILO                          *
C*                                                                    *
C*                                                                    *
C*                                                                    *
C*    CHAMADA POR : GWAVE,                                            *
C*                                                                    *
C*          CHAMA :                                                   *
C*                                                                    *
C*                                                                    *
C**********************************************************************
C                                                                     -
C   PARAMETROS :                                                      -
C                                                                     -
C     ENTRADA :
C            ISEED - SEED PARA GERAR O PRIMEIRO NUMERO
C            NWAVE - NUMERO DE ONDAS
C     SAIDA :
C            FTN   - FASES ALEATORIAS
C
C----------------------------------------------------------------------
C     USE MSIMSL - removed for gfortran portability
      IMPLICIT REAL*8 (A-H,O-Z)
      DIMENSION FTN(NWAVE),VA(1)
C
C--------GENERATION OF SETS OF STANDARD NORMAL VARIABLES
C
      PI = DACOS(-1.0D0)
	CALL RNSET(ISEED)
      KN = 1
      DO J = 1, NWAVE
	   CALL DRNUN(KN,VA)
         FTN(J) = VA(1)*2.D0*PI
      ENDDO
C
      RETURN
      END
      PROGRAM GERASINAL
C**********************************************************************
C*                                                                    *
C*                                                                    *
C*                                                                    *
C*    GSINAL   :  GERAR SERIES TEMPORAIS DE UM SINAL CUJO             *
C*                ESPECTRO E OBTIDO CRUZANDO-SE O RAO DO              *
C*                SINAL COM ESPECTRO DO MAR.							*
C*                LEVA EM CONTA A DEFASAGEM X                         *
C*                                                                    *                                                                    *
C**********************************************************************
                                                                     
C-----------------------------------------------------------------------

      IMPLICIT REAL*8 (A-H,O-Z)

      PARAMETER (NWP=5000,NSIM=100,NTS=500000,NB=1000)

c     DIMENSION AN(NWP),WN(NWP),FTN(NWP)
c	DIMENSION ANA(NWP),FTA(NWP),BN(NWP,NWP),BP(NWP,NWP)
c	DIMENSION WCJ(2*NWP),FTJ(2*NWP),YJ(2*NWP)
	REAL*8,ALLOCATABLE::AN(:),WN(:),FTN(:)
	REAL*8,ALLOCATABLE::ANA(:),FTA(:),BN(:,:),BP(:,:)
	REAL*8,ALLOCATABLE::WCJ(:),FTJ(:),YJ(:)

c     DIMENSION ISE(NSIM),XMAX1(NSIM),CORR(NSIM),CORR2(NSIM),TSP(NSIM,4)
c	DIMENSION WTM(NSIM),WMM(NSIM),W3M(NSIM),WPM(NSIM),WKM(NSIM)
c	DIMENSION WLM(NSIM),WLPM(NSIM),XKOT(NSIM),VMT(NSIM),VMTL(NSIM)
	REAL*8,ALLOCATABLE::ISE(:),XMAX1(:,:),CORR(:),CORR2(:),TSPM(:,:)
	REAL*8,ALLOCATABLE::WTM(:,:),WMM(:,:),W3M(:,:),WPM(:,:),WKM(:,:)
	REAL*8,ALLOCATABLE::WLM(:,:),WLPM(:,:),XKOT(:),VMT(:,:),VMTL(:,:)
	REAL*8,ALLOCATABLE::XMAX11(:),TSPD(:,:),TSPS(:,:),TSPK(:,:)

c	DIMENSION VX1(NTS),VX2(NTS),CDF(NTS),NSTZ(NTS),PEAK(NTS)
	REAL*8,ALLOCATABLE::VX1(:),VX2(:),CDF(:),NSTZ(:),PEAK(:)

	CHARACTER*40 FILEI , FILEO , FILET , RUNFILE, NOME,
     *             NOMAUX, BRANCO, NOMEW , NOMAUXW, BRANCOW,
     *             FILEIW, FILEOW, FILETW
	CHARACTER*132 CARTAO
	CHARACTER*13  B,C,D
	CHARACTER*2 EXT(40),BCD,BBCD,AA,BAAA,AAA,EE
	CHARACTER*1 MNL,FL,AGFSN
	LOGICAL W3P

	REAL*8,ALLOCATABLE::ELEV(:),VEL(:,:),ACEL(:,:),ELEV2(:),VEL2(:,:)
	REAL*8,ALLOCATABLE::NZETA(:,:),ZETA(:),AUX(:),AUXX(:),WIND(:)
	REAL*8 LAMB1,LAMB2,LAMB3,LAMB4,TAU3,TAU4
	REAL*8 LAMB1H,LAMB2H,TAU3H,TAU4H
	REAL*8 GAMMAH,BH,CH,KAPAH,AMX3H,AMX2H,AMX1H,AGF,MAX
	REAL*8 AMAT(4,4),BMAT(4),CMAT(4),VVET(4),AVET(4),ALFAA(4),XMPVA(4)
	REAL*8 XMM(4),DPM(4),XDM(4),XMD(4),XDD(4),XMS(4),XDS(4),XMK(4)
	REAL*8 XDK(4),XM1(4),XD1(4),XM2(4),XD2(4),XM3(4),XD3(4),XM4(4)
	REAL*8 XD4(4),XM5(4),XD5(4),XM6(4),XD6(4),XM7(4),XD7(4),XM8(4)
	REAL*8 XD8(4),XM9(4),XD9(4)

C-----------------------------------------------------------------------

	BRANCO  = ' '
	BRANCOW  = ' '
	RUNFILE = 'RUNFILE.SIN'
	NS=1;NSIMUL=1;NSS=1

      OPEN(10,FILE=RUNFILE,STATUS='OLD')

C------IDENTIFICADOR

	READ(10,154) NOME
	READ(10,154) NOMEW
154   FORMAT(A40)

	J = 0
	J1 = 0
      NOMAUX = BRANCO
      NOMAUXW = BRANCOW
      DO  K = 1, 40                                                           
          IF ( NOME(K:K) .NE. ' ' ) THEN                                         
             J = J + 1                                                           
             NOMAUX(J:J) = NOME(K:K)                                             
          ENDIF                                                                  
          IF ( NOMEW(K:K) .NE. ' ' ) THEN                                         
             J1 = J1 + 1                                                           
             NOMAUXW(J1:J1) = NOMEW(K:K)                                             
          ENDIF
      ENDDO                                                                  
 	BRANCO = NOMAUX
	BRANCOW = NOMAUXW

      I0 = INDEX (BRANCO, ' ' ) - 1
      IF( I0 .LT. 1 ) I0 = LEN(BRANCO)
      I1 = INDEX (BRANCOW, ' ' ) - 1
      IF( I1 .LT. 1 ) I1 = LEN(BRANCOW)

C-----ARQUIVOS DE PROCESSAMENTO

	FILEI = BRANCO(1:I0)//'.'//'DAT'
      FILEO = BRANCO(1:I0)//'.'//'SAI'
	FILET = BRANCO(1:I0)//'.'//'TMP'
	FILEIW = BRANCOW(1:I1)//'.'//'DAT'
      FILEOW = BRANCOW(1:I1)//'.'//'SAI'
	FILETW = BRANCOW(1:I1)//'.'//'TMP'

      WRITE (*,*) '    FILE NAMES  '
      WRITE (*,*) '*** INPUT FILE     = ',FILEI
      WRITE (*,*) '*** OUTPUT FILE    = ',FILEO
      WRITE (*,*) '*** TEMPORARY FILE = ',FILET
      WRITE (*,*) '*** INPUT FILE     = ',FILEIW
      WRITE (*,*) '*** OUTPUT FILE    = ',FILEOW
      WRITE (*,*) '*** TEMPORARY FILE = ',FILETW
      WRITE (*,*) '*** TEMPORARY FILE = ','ANEST.TMP'
	WRITE (*,*)

      OPEN (UNIT=7,FILE=FILEI,STATUS='OLD',RECL=132)
	OPEN (UNIT=6,FILE=FILEO,STATUS='UNKNOWN')
	OPEN (UNIT=5,FILE=FILET,STATUS='UNKNOWN',RECL=132)
      OPEN (UNIT=70,FILE=FILEIW,STATUS='OLD',RECL=132)
	OPEN (UNIT=60,FILE=FILEOW,STATUS='UNKNOWN')
	OPEN (UNIT=50,FILE=FILETW,STATUS='UNKNOWN',RECL=132)

C-----GERA O ARQUIVO TEMPORÁRIO DE LEITURA

	SK = 1.5E+07

      INP = 5
	ITM = 7
      CALL BLRMRK(ITM,INP)

C-----CHAMA O ARQUIVO DE ESPECTRO DE VENTO SE FOR SOLICITADO
	
	READ (5,*) SPECW
	IF (SPECW.NE.1) THEN
	WRITE(6,*) 'TIPO DE ANÁLISE = VENTO+ONDA+CORRENTE'
	ELSE
	WRITE(6,*) 'TIPO DE ANÁLISE = ONDA+CORRENTE & ARQUIVO DE VENTO IGN
     *            ORADO'
	ENDIF
	WRITE(6,*)

C-----LEITURA DO ARQUIVO DE ONDAS 

	READ(5,*) IESP
	WRITE(6,89) IESP

89    FORMAT (T5,'SPECTRUM TYPE = ',I5,' (<=1 : PIERSON MOSKOVITZ)',/,
     *        T5,'                ',5X,' ( =2 : JONSWAP)',/,
     *        T5,'                ',5X,' (>=3 : RECTANGULAR)',//)

      IF (IESP.LE.1) THEN

C-----ESPECTRO PIERSON MOSKOVITZ

         READ(5,*) HS, TZ
	   WRITE(6,10)HS, TZ
	   READ(5,*) NW
	   WRITE(6,*)'DIVISOES DO ESPECTRO PIERSON MOSKOVITZ: ',NW
	   IF (NW.GT.NWP) THEN 
	   WRITE(*,*) 'NUMERO DE DIVISOES DO ESPECTRO MAIOR QUE 5000'
	   STOP
	   ENDIF
      ELSE

      IF (IESP.EQ.2) THEN

C-----ESPECTRO JONSWAP

         READ(5,*) HS, TZ
	   WRITE(6,10)HS, TZ
	   READ(5,*) NW
	   WRITE(6,*)'DIVISOES DO ESPECTRO JONSWAP: ',NW
	   IF (NW.GT.NWP) THEN 
	   WRITE(*,*) 'NUMERO DE DIVISOES DO ESPECTRO MAIOR QUE 5000'
	   STOP
	   ENDIF
      ELSE

C-----ESPECTRO RETANGULAR

         READ (5,* ) WI, WF, DENSP
	   WRITE(6,11) WI, WF, DENSP
	ENDIF
	ENDIF

10    FORMAT(
     *       T5,'HS (M)   =',F12.5,/,
     *       T5,'TZ (S)   =',F12.5,//)
11    FORMAT(T5,'INITIAL FREQUENCY = ',F12.5,/,
     *       T5,'FINAL FREQUENCY   = ',F12.5,/,
     *       T5,'SPECTRAL DENSITY  = ',F12.5,//)

C-----ALOCAÇÃO DE MATRIZES EM NW
      ALLOCATE (AN(NW),WN(NW),FTN(NW))
	ALLOCATE (ANA(NW),FTA(NW),BN(NW,NW),BP(NW,NW))
	ALLOCATE (WCJ(2*NW),FTJ(2*NW),YJ(2*NW))


	READ(5,'(A)') CARTAO
	READ(CARTAO,*,END=98) T, DT, NSIMUL,IT, XKD, XKM

C-----ALOCAÇÃO DE MATRIZES EM NSIMUL
      ALLOCATE(ISE(NSIMUL),XMAX1(NSIMUL,4),CORR(NSIMUL),CORR2(NSIMUL))
	ALLOCATE(TSPM(NSIMUL,4),WTM(NSIMUL,4),WMM(NSIMUL,4),W3M(NSIMUL,4))
	ALLOCATE(WPM(NSIMUL,4),WKM(NSIMUL,4),WLM(NSIMUL,4),WLPM(NSIMUL,4))
	ALLOCATE(XKOT(NSIMUL),VMT(NSIMUL,4),VMTL(NSIMUL,4),TSPD(NSIMUL,4))
	ALLOCATE(XMAX11(NSIMUL),TSPS(NSIMUL,4),TSPK(NSIMUL,4))

98    CONTINUE

C-----ESCREVENDO NO ARQUIVO DE SAIDA

	NSTEP = IDINT(T/DT) + 1
	TA = (NSTEP-1)*DT
	IF (TA.LT. T ) NSTEP = NSTEP + 1
	WRITE(6,20) NSIMUL, T, DT, NSTEP, IT
20    FORMAT(//, T5,'NO. SIMULACOES                  =', I5,/,
     *           T5,'TEMPO TOTAL DAS SIMULACOES (S)  =', F12.5,/,
     *           T5,'INTERVALO DE TEMPO (S)          =', F12.5,/,
     *           T5,'NUMERO DE STEPS                 =', I12   ,/,
     *           T5,'TIPO DE SINAL                   =', I12,
     *              ' (1) - ELEVAÇÃO DE ONDA',/,
     *           T5,'                                 ', 12X,
     *              ' (2) - FORÇA HIDRODINÂMICA APLICADA DIRETAMENTE',/,
     *           T5,'                                 ', 12X,
     *              ' (3) - FORÇA HIDRODINÂMICA MASSA ADICIONAL E AMORTE
     *C HIDRO',//)

	IF (IT.EQ.1) XKD=0.D0
	IF (IT.EQ.2) XKD=XKD
	IF (IT.EQ.3) XKD=XKD
	IF (IT.EQ.1) XKM=0.D0
	IF (IT.EQ.2) XKM=XKM
	IF (IT.EQ.3) XKM=XKM

	   WRITE(6,23) XKD, XKM

23    FORMAT(T5,'MORISON EQUATION PARAMETERS',//
     *       T5,'DRAG PROPORTIONAL TERM    = ', G12.5,/,
     *       T5,'INERTIA PROPORTIONAL TERM = ', G12.5,//)
	IF (NSTEP .GT. 500000) THEN
	   WRITE(6,*) 'REDIMENSIONAR ZNETA'
	   STOP 'REDIMENSIONAR ZNETA'
	ENDIF
	IF (NSIMUL .GT. NSIM) THEN
	   WRITE(6,*)'NUMERO MAXIMO DE SIMULACOES EH 100.',
     *             'REDIMENSIONAR NSIMUL'
	   STOP 'REDIMENSIONAR NSIM'
	ENDIF

      IF (NSIMUL.GT.0) THEN	 
	   WRITE(6,30)
	   READ (5,*) T3H
	   READ (5,*) ISEED
	   DO I = 1, NSIMUL
	      ISE(I) = ISEED * I
            WRITE(6,35) I, ISE(I)
	   ENDDO
	ENDIF
30    FORMAT (/,T5,'SEEDs PARA GERACAO DAS FASES ALEATORIA',/) 
35    FORMAT (T5,'SIMUL N0 = ', I5, T25,'SEED =', F12.0)   


C-----LEITURA DE PARAMETROS

	READ (5,*) VCOR
	WRITE(6,62) VCOR
62	FORMAT(//,T5,'CURRENT VELOCITY (M/S) = ', G12.5)

	READ (5,*) PROF
	WRITE(6,162) PROF
162	FORMAT(//,T5,'DEPTH (METERS) = ', G12.5)

	READ (5,*) DIAM,AREA
	WRITE(6,262) DIAM, AREA
262	FORMAT(//,T5,'DIAMETER (METERS) = ', G12.5,'AREA (METERS^2) = ',G1
     *       2.5)

	READ(5,*) MNL, FL

C-----PROCESSO DE AMORTECIMENTO DO TRANSIENTE

	READ(5,*) AGFSN
	READ(5,*) AGF

C-----DADOS A SEREM TRATADOS
	READ(5,*) AAA,BCD

C ----SETA VALORES INICIAIS

	PI = DACOS(-1.0D0)
	IF (IESP.LE.2) THEN
	   WI = 0.00D0
	   WF = 3.00D0
	ENDIF
	DW = (WF-WI)/DFLOAT(NW)
	AREASP = 0.D0
	AREAS2 = 0.D0
	AREAS4 = 0.D0

C-----GERACAO DOS NSIMUL SINAIS ALEATORIOS

101   FORMAT(T5,'PROCESSING SIMULATION # ',I5)

C--------PARAMETROS DO ESPECTRO

      DO I = 1, NW
         WA = DFLOAT(I-1)*DW + WI
	   WB = DFLOAT(I)*DW + WI
	   WIN = (WA+WB)/2.0D0 
         IF (WIN.LE.0.1) THEN
	   SN = 0.0D0
	   ELSE
	      IF (IESP.EQ.1) THEN                                                  
             CALL PIERSON ( HS, TZ, WIN, SN)
	      ENDIF
	      IF (IESP.EQ.2) THEN
              CALL JONSWAP ( HS, TZ, WIN, SN)
            ENDIF
	      IF (IESP.GE.3) THEN	    
		    SN = DENSP
            ENDIF
	   ENDIF
         AW = (SN*2.D0*DW)**.5
         AREASP = AREASP + SN*DW
	   AREAS2 = AREAS2 + SN*DW*WIN*WIN
	   AREAS4 = AREAS4 + SN*DW*WIN*WIN*WIN*WIN
	   AN(I) = AW
	ENDDO	   
	F0 = (1.D0/(2.D0*PI))*DSQRT(AREAS2/AREASP)
	FM = (1.D0/(2.D0*PI))*DSQRT(AREAS4/AREAS2)
	FLB = DSQRT(1.D0-(AREAS2*AREAS2/(AREASP*AREAS4)))
	XK = AREAS2/(DSQRT(AREAS4))

	WRITE (6,150) DSQRT(AREASP), F0, FM, FLB, 
     *              DSQRT(AREAS2), DSQRT(AREAS4)

150   FORMAT (//,T5,'PARAMETERS of SEA SURFACE ELEVATION',//,
     *           T5,'STANDARD DEV. (SPECTRUM)              = ',E12.5,/,
     *           T5,'ZERO UPCROSSING FREQ. (SPECTRUM)      = ',E12.5,/,
     *           T5,'PEAKS FREQUENCY (SPECTRUM)            = ',E12.5,/,
     *           T5,'BANDWIDTH FACTOR                      = ',E12.5,//,
     *           T5,'SEA SURFACE VELOCITY STD. DEV.        = ',E12.5,/,
     *           T5,'SEA SURFACE ACELERATION STD. DEV.     = ',E12.5,//)
      IF (IT.EQ.3) WRITE(6,151) XKD/XKM,XKD*AREAS2/(XKM*DSQRT(AREAS4))
151   FORMAT(T5,'DRAG/INERTIA RATIO IN MORISON EQUATION (DIRECT,SPECTRUM
     *)= ',E12.5,E12.5,//)

C-----T3H => LEITURA ANTERIOR (10800-3H;21600-6H)
C-----ELEVAÇÃO DE ONDA
         XMPV = DSQRT(AREASP*2.D0*DLOG(F0*T3H))
	   ALFA = DSQRT(2.D0*DLOG(F0*T3H)/AREASP)
	   DPT  = PI/(ALFA*DSQRT(6.D0))
	   XMT = XMPV + 0.5772D0/ALFA

      WRITE(6,63)T3H/3600,XMT, DPT, XMPV
63    FORMAT(//,T5,'THEORETICAL RESULTS FOR SEA SURFACE ELEVATION ',F9.2
     *          ,' H',//,T5,'EXTREME EXPECTED VALUE      = ',F12.5,/,
     *          T5,'EXTREME STANDARD DEVIATION  = ',F12.5,/,
     *          T5,'EXTREME MOST PROBABLE VALUE = ',F12.5,// )

C--------PROCESSO DE OBTENCAO DOS PARAMETROS ESTATISTICOS PELO ESPECTRO PARA VELOCIDADE 

         XMPV = (AREAS2*2.D0*DLOG(F0*T3H))
	   ALFA = 1.D0/(2.D0*AREAS2)
	   DPT  = PI/(ALFA*DSQRT(6.D0))
	   XMT = XMPV + 0.5772D0/ALFA
      WRITE(6,64)T3H/3600,XMT, DPT, XMPV
64    FORMAT(//,T5,'THEORETICAL RESULTS FOR SEA SURFACE VELOCITY ',F9.2
     *          ,' H',//,T5,'EXTREME EXPECTED VALUE      = ',F12.5,/,
     *          T5,'EXTREME STANDARD DEVIATION  = ',F12.5,/,
     *          T5,'EXTREME MOST PROBABLE VALUE = ',F12.5,// )

C--------PROCESSO DE OBTENCAO DOS PARAMETROS ESTATISTICOS PELO ESPECTRO PARA ACELERAÇÃO 

         FATOR = DSQRT(AREAS4)
	   XLIM = 1.D0/(2.D0*XK)
	   XNP = FM*T3H
	   FEX  = 1.D0 -(1.D0/XNP)
	   FCL = 1.D0 - DEXP(-0.5D0*XLIM*XLIM)
	   IF (FEX.LE.FCL) THEN
	      XMPV = DSQRT(-2.D0*DLOG(1.D0-FEX))
	   ELSE
	      XMPV = -(DLOG(1.D0-FEX))*2.D0*XK + (1.D0/(4.D0*XK))
	   ENDIF
	   XMPV = XMPV*FATOR	   

      WRITE(6,65)T3H/3600,XMT, DPT, XMPV
65    FORMAT(//,T5,'THEORETICAL RESULTS FOR SEA SURFACE ACCELERAT ',F9.2
     *          ,' H',//,T5,'EXTREME EXPECTED VALUE      = ',F12.5,/,
     *          T5,'EXTREME STANDARD DEVIATION  = ',F12.5,/,
     *          T5,'EXTREME MOST PROBABLE VALUE = ',F12.5,// )

      IF (NSIMUL.EQ.0) STOP


C-----INÍCIO DO PROCESSO DE SIMULACAO INDIVIDUAL DE TODO O PROCESSO ALEATORIO

	DO NS = 1, NSIMUL

C-----ESPECTRO DE VENTO
	ALLOCATE(WIND(NSTEP))
	IF (SPECW.NE.1) THEN
	WIND=0.D0
      NSTEP= IDINT(T/DT) + 1
	CALL SPECTWIND(NSIMUL,NSTEP,T3H,WIND,ITW,DT,AREAW,NS)
      ITW=0;AREAW=0.D0
	ELSE
	WIND=0.D0;ITW=0.D0;AREAW=0.D0
	ENDIF

C-----SIMULACAO DA ELEVACAO

      NSTEP= IDINT(T/DT) + 1
	   WRITE(*,101) NS
	   ISEED = ISE(NS)
         CALL GERAFA ( ISEED, NW, FTN )
         DO I = 1, NW
            WA = DFLOAT(I-1)*DW + WI
	      CALL DRNUN(1,FA)
	      WN(I) = WA + DW*FA
	   ENDDO	   

C-----ALOCA VETORES EM CADA SIMULACAO PARA REDUZIR MEMORIA

	ALLOCATE(NZETA(NSTEP,FLOOR(PROF)),ZETA(NSTEP))
	ALLOCATE(ELEV(NSTEP),VEL(NSTEP,2*FLOOR(PROF)),ACEL(NSTEP,2*FLOOR
     *        (PROF)),ELEV2(NSTEP),VEL2(NSTEP,FLOOR(PROF)),AUX(2*FLOOR
     *        (PROF)),AUXX(2*FLOOR(PROF)))
	   ELEV = 0.D0
	   VEL  = 0.D0
	   ACEL = 0.D0
	   NZETA= 0.D0
	   ZETA = 0.D0

C-----GERACAO DO MAR LINEAR USANDO NUMEROS COMPLEXOS

C--------ELEVACAO LINEAR

         CALL GERACMPLX (NW,NSTEP,WN,FTN,AN,DT,ELEV,1)

C--------VELOCIDADE LINEAR

	   DO I = 1, NW
	      FTA(I) = FTN(I) - PI/2.D0
	      ANA(I) = -WN(I)*AN(I)
	   ENDDO
         CALL GERACMPLXV (NW,NSTEP,WN,PROF,FTA,ANA,DT,VEL,1)
	FTA=0.D0
	ANA=0.D0

C--------ACELERACAO LINEAR

	   DO I = 1, NW
	      FTA(I) = FTN(I) 
	      ANA(I) = -WN(I)*WN(I)*AN(I)
	   ENDDO
         CALL GERACMPLXV (NW,NSTEP,WN,PROF,FTA,ANA,DT,ACEL,2)
	FTA=0.D0
	ANA=0.D0

C-----------------------------------------------------------------------

C-----TERMO NAO LINEAR DA SIMULACAO DO MAR ALEATORIO
	
	ELEV2=0.D0
	IF (MNL.EQ.'N') THEN
	  GOTO 350
	ELSE
	  WRITE(*,*) 'CALL TERMOSTF'
	  CALL TERMOSTF (NW,WN,PROF,BN,BP)

C--------ELEVACAO DE SEGUNDA ORDEM - MÉTODO FAST

	IF (FL.EQ.'F') THEN
	  WRITE(*,*) 'CALL ASSEMBLMN - ELEVAÇÃO ORDEM 2 (FAST)'
	  CALL ASSEMBLMN(NW,WN,FTN,BN,BP,AN,WCJ,FTJ,YJ,DW,DT,NSTEP,
     *                  ELEV2,1)
	  DO I=1,NSTEP
	    ELEV(I) = ELEV(I) + ELEV2(I)
	  ENDDO
	ELEV2=0.D0

C--------VELOCIDADE DE SEGUNDA ORDEM - MÉTODO FAST
	WCJ=0.D0
	FTJ=0.D0
	YJ=0.D0
	VEL2=(0.D0,0.D0)
	  DO I = 1, NW
	    FTA(I) = FTN(I) - PI/2.D0
	    ANA(I) = -WN(I)*AN(I)
	  ENDDO
	  WRITE(*,*) 'CALL ASSEMBLMNV - VELOCIDADE ORDEM 2 (FAST)'
	  CALL ASSEMBLMNV(NW,WN,PROF,FTA,BN,BP,ANA,WCJ,FTJ,YJ,DW,DT,NSTEP,
     *                  VEL2,1,1)
	    DO N = 1, NSTEP
	      DO I = 1,FLOOR(PROF)
	        VEL(N,I) = VEL(N,I) + VEL2(N,I)
	      ENDDO
	    ENDDO

	VEL2=(0.D0,0.D0)
	FTA=0.D0
	ANA=0.D0

C--------ACELERAÇÃO DE SEGUNDA ORDEM - MÉTODO FAST
	WCJ=0.D0
	FTJ=0.D0
	YJ=0.D0
	VEL2=(0.D0,0.D0)
	  DO I = 1, NW
	      FTA(I) = FTN(I) 
	      ANA(I) = -WN(I)*WN(I)*AN(I)
	  ENDDO
	  WRITE(*,*) 'CALL ASSEMBLMNV - ACELERAÇÃO ORDEM 2 (FAST)'
	  CALL ASSEMBLMNV(NW,WN,PROF,FTA,BN,BP,ANA,WCJ,FTJ,YJ,DW,DT,NSTEP,
     *                  VEL2,2,2)
	    DO N = 1, NSTEP
	      DO I = 1,FLOOR(PROF)
	        ACEL(N,I) = ACEL(N,I) + VEL2(N,I)
	      ENDDO
	    ENDDO
	VEL2=(0.D0,0.D0)
	FTA=0.D0
	ANA=0.D0

	ENDIF

C-----------------------------------------------------------------------

C--------ELEVACAO DE SEGUNDA ORDEM - MÉTODO LENTO

	IF (FL.EQ.'L') THEN
 	  WRITE(*,*) 'CALL GERACMPLX2 - ELEVAÇÃO ORDEM 2 (LENTO)'
	  CALL GERACMPLX2 (NW,NSTEP,WN,FTN,AN,DT,BP,BN,ELEV2,1)
	  DO I=1,NSTEP
	    ELEV(I) = ELEV(I) + ELEV2(I)
	  ENDDO

C--------VELOCIDADE DE SEGUNDA ORDEM - MÉTODO LENTO
	VEL2=(0.D0,0.D0)
	  DO I = 1, NW
	    FTA(I) = FTN(I)
	    ANA(I) = AN(I)
	  ENDDO
	  WRITE(*,*) 'CALL GERACMPLX2V - VELOCIDADE ORDEM 2 (LENTO)'
	  CALL GERACMPLX2V (NW,NSTEP,WN,PROF,FTA,ANA,DT,BP,BN,VEL2,1,1)
	    DO N = 1, NSTEP
	      DO I = 1,FLOOR(PROF)
	        VEL(N,I) = VEL(N,I) + VEL2(N,I)
	      ENDDO
	    ENDDO
	VEL2=0.D0
	FTA=0.D0
	ANA=0.D0

C--------ACELERAÇÃO DE SEGUNDA ORDEM - MÉTODO LENTO
	VEL2=(0.D0,0.D0)
	  DO I = 1, NW
	      FTA(I) = FTN(I) 
	      ANA(I) = AN(I)
	  ENDDO
	  WRITE(*,*) 'CALL GERACMPLX2V - ACELERAÇÃO ORDEM 2 (LENTO)'
	  CALL GERACMPLX2V (NW,NSTEP,WN,PROF,FTA,ANA,DT,BP,BN,VEL2,2,2)
	    DO N = 1, NSTEP
	      DO I = 1,FLOOR(PROF)
	        ACEL(N,I) = ACEL(N,I) + VEL2(N,I)
	      ENDDO
	    ENDDO
	VEL2=0.D0
	FTA=0.D0
	ANA=0.D0

	ENDIF

C-----CASO O PROCESSO SEJA LINEAR (LINHA 350)

350	ENDIF

C-----CALCULA OS TERMOS VEL E ACEL ACIMA DA SUPERF EXTRAP POL 3O GRAU

C-------NUMERO DE PONTOS MAXIMO SOBRE SUPERF
	  MAX=0.D0
	  DO I = 1,NSTEP
	    IF (FLOOR(ELEV(I)).GT.MAX) THEN
	    MAX=FLOOR(ELEV(I))
	    ENDIF
	  ENDDO

C-------TERMOS DO POLINOMIO DE 3O GRAU
        DO I=1,4
	    DO J=1,4
		AMAT(I,J)=(FLOOR(PROF)-I+1)**(4-J)
	    ENDDO
	  ENDDO
        DO N = 1,NSTEP
	  ENDDO

C-------TERMOS DA REGRESSAO POLINOMIAL 3O GRAU
	  DO N = 1,NSTEP
	   AUX=0.D0
	   AUXX=0.D0
	   BMAT=0.D0
	   VVET=0.D0
		 DO I=1,FLOOR(PROF)+MAX
	       AUX(I+MAX)=VEL(N,I)
	       AUXX(I+MAX)=ACEL(N,I)
	     ENDDO
           DO I=1,4
		   BMAT(I)=AUX(I+MAX)
	       CMAT(I)=AUXX(I+MAX)
           ENDDO
       	   CALL GAUSS (AMAT,VVET,BMAT,4,0,0,0,0,0,0)
	       CALL GAUSS (AMAT,AVET,CMAT,4,0,0,0,0,0,0)
		 DO I =  1,MAX
	        AUX(I)=VVET(1)*((FLOOR(PROF)+MAX+1-I)**3)+VVET(2)*
     &               ((FLOOR(PROF)+MAX+1-I)**2)+VVET(3)*(FLOOR(
     &               PROF)+MAX+1-I)+VVET(4)
	        AUXX(I)=AVET(1)*((FLOOR(PROF)+MAX+1-I)**3)+AVET(2)*
     &                ((FLOOR(PROF)+MAX+1-I)**2)+AVET(3)*(FLOOR(
     &                PROF)+MAX+1-I)+AVET(4)
		 ENDDO
	     DO I=1,FLOOR(PROF)
	     VEL(N,I)=AUX(I)
	     ACEL(N,I)=AUXX(I)
	     ENDDO
	   ENDDO

C-----ESCREVENDO NO ARQUIVO AS ELEVAÇÕES DE ONDA (LINEAR OU NÃO-LINEAR)

      OPEN(112,FILE='ELEVACAO.SAI',STATUS='UNKNOWN')
	WRITE(112,*) '$ MÉTODO NÃO-LINEAR (S/N) FAST OU LENTO (F,L)'
	WRITE(112,*) MNL, FL
	WRITE(112,*)
      WRITE(112,*) 'SIMULACAO NUMERO',NS
	WRITE(112,*)
	    DO I=1,NSTEP
	      WRITE(112,203) (I-1)*DT,ELEV(I)
  203       FORMAT(2(F15.5))
		ENDDO

C-----------------------------------------------------------------------

C-----INÍCIO DA ROTINA PARA CHAMAR O PROGRAMA ANEST

	IF (IT.NE.1) THEN
	  WRITE(*,*) 'CALL ANEST DYNAMIC'
	  CALL ANEST(PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VEL,XKM,AREA,ACEL
     *            ,NSTEP,DT,VCOR,WIND,ITW,AREAW,NS)
	ENDIF
      VEL=0.D0
	ACEL=0.D0
	CLOSE(112)

C-----------------------------------------------------------------------

C-----ALOCAÇÃO DE MMATRIZES EM NSTEP
	ALLOCATE (VX1(NTS),VX2(NTS),CDF(NTS),NSTZ(NTS),PEAK(NTS))

C-----ESCOLHA DO PARÂMETRO PARA ANÁLISE ESTATÍSTICA

	DO IJ = 1,4
C	PARA IMPRIMIR TODOS OS PARÂMETROS
	IF (IJ.EQ.1) THEN; BBCD=BCD;BAAA=AAA;ENDIF
	IF (IJ.EQ.2) THEN; BBCD='N';BAAA=' 1';ENDIF
	IF (IJ.EQ.3) THEN; BBCD='Q';BAAA=' 1';ENDIF
	IF (IJ.EQ.4) THEN; BBCD='M';BAAA=' 1';ENDIF


	IF (IT.EQ.1.AND.IJ.EQ.1) THEN
	  DO K = 1, NSTEP
	  ZETA(K)=ELEV(K)
	  ENDDO
	ENDIF
	
	IF (BBCD.EQ.'DX'.OR.BBCD.EQ.'DY'.OR.BBCD.EQ.'RZ') THEN
	OPEN(15,FILE='DESLOCAMENTO.SAI',STATUS='UNKNOWN')
	IF (IT.NE.1) THEN
	  ZETA=0.D0
	  K=0.D0
	  AA='AA'
	    DO I=1,1E8
	    READ(15,323) AA,B,C,D
		WRITE(B,*) B
	    WRITE(C,*) C
	    WRITE(D,*) D
	      IF (AA.EQ.BAAA) THEN
	      READ(B,*)BB
	      READ(C,*)CC
	      READ(D,*)DD
		  K=K+1
		    IF (BBCD.EQ.'DX') ZETA(K)=BB
	        IF (BBCD.EQ.'DY') ZETA(K)=CC
	        IF (BBCD.EQ.'RZ') ZETA(K)=DD
	  	  ENDIF
		IF(AA.EQ.'OK') GOTO 324
		ENDDO
324	    NSTEP=K
          K=0.D0
	ENDIF
	CLOSE(15)
	ENDIF

	IF (BBCD.EQ.'N'.OR.BBCD.EQ.'Q'.OR.BBCD.EQ.'M') THEN
	OPEN(15,FILE='ESFORCOS_INTERNOS.SAI',STATUS='UNKNOWN')
	  ZETA=0.D0
	  K=0.D0
	  AA='AA'
	  EE='EE'
	    DO I=1,1E9
	    READ(15,326) AA,EE,B,C,D
		IF(AA.EQ.'OK') GOTO 325
		WRITE(B,*) B
	    WRITE(C,*) C
	    WRITE(D,*) D
		  IF (AA.EQ.EE.AND.AA.EQ.BAAA) THEN
	      READ(B,*)BB
	      READ(C,*)CC
	      READ(D,*)DD
		  K=K+1
		    IF (BBCD.EQ.'N') ZETA(K)=BB
	        IF (BBCD.EQ.'Q') ZETA(K)=CC
	        IF (BBCD.EQ.'M') ZETA(K)=DD
	  	  ENDIF
		ENDDO
325	    NSTEP=K
          K=0.D0
	CLOSE(15)
	ENDIF

323	FORMAT(A4,A16,A18,A18)
326	FORMAT(A7,A9,A11,A15,A15)
	

C-----AMPLITUDE MAXIMA DO SINAL

         VMAX = -10E+20
	   VMIN	= -VMAX
	   DO K = 1, NSTEP
	      IF (VMAX.LT.ZETA(K)) THEN 
		     VMAX = ZETA(K)
	         TMAX = DFLOAT(K-1)*DT
	      ENDIF
		  IF (VMIN.GT.ZETA(K)) THEN
		     VMIN = ZETA(K)
	         TMIN = DFLOAT(K-1)*DT
	      ENDIF
	   ENDDO
	   XMAX1(NS,IJ) = VMAX
	   WRITE(6,*)
	   WRITE(6,*)
	   WRITE(6,*)    '--------------------------------------------------'
		IF (IJ.EQ.1) WRITE(6,*) 'PARÂMETRO DE ANÁLISE' 
		IF (IJ.EQ.2) WRITE(6,*) 'ESFORÇO NORMAL NA BASE'
		IF (IJ.EQ.3) WRITE(6,*) 'ESFORÇO CORTANTE NA BASE'
		IF (IJ.EQ.4) WRITE(6,*) 'MOMENTO FLETOR  NA BASE'
	   WRITE(6,*) 'MAXIMO DA SERIE (XMAX) = ',XMAX1(NS,IJ)
	   WRITE(6,*) '--------------------------------------------------'
	     IF(XMAX1(NS,IJ).GT.99999.0) THEN
	     WRITE(6,*) '## SIMULACAO IGNORADA POR NAO CONVERGIR ##'
	     ENDIF
	   WRITE(6,*)
	   WRITE(6,*)
	
C-------JANELA AO REDOR DO MAXIMO-------------------------------------
C UTILIZADO PARA DEFINIR UMA REGIAO PROXIMA AO MAXIMO MAIS REFINADA
C NAO E EFETIVA NA ANALISE DINAMICA PQ PRECISARIAMOS DE TEMPO LONGO ANTES PARA
C NAO LEVAR EM CONTA O TRANSIENTE E APOS PARA A DIFERENCA DE FASE FORCA X RESP
C ALGO SIMILAR PODERIA SER USADO PARA REFINR A CARGA PROXIMO AOS MAXIMOS
C NAO FOI ALTERADO PARA ANALISE DINAMICA E SE FOR UTILIZADO PRECISA DE AJUSTE
C
C        TI = TMAX - 10.D0
C	   TS = TMAX + 10.D0
C	   DTI = DT/10.D0
C	   NI = IDINT(TI/DTI)
C	   NF = IDINT(TS/DTI)
C
C         XMAJ = -20e+20
C	   DO N = NI, NF
C	      TIME = DFLOAT(N)*DTI
C	      ELEI = 0.D0
C	      VELI = 0.D0
C	      ACEI = 0.D0
C	      DO K = 1, NW
C	         ELEI = ELEI + AN(K)*DSIN(WN(K)*TIME+FTN(K))
C	         VELI = VELI - WN(K)*AN(K)*DSIN(WN(K)*TIME+FTN(K))
C			 ACEI = ACEI - WN(K)*WN(K)*AN(K)*DCOS(WN(K)*TIME+FTN(K)) 
C	      ENDDO
C	      IF (IT.EQ.2) ELEI = VELI*DABS(VELI)
C            IF (IT.EQ.3) THEN
C	         ELEI = XKD*VELI*DABS(VELI) + XKM*ACEI
C	      ENDIF
C	      IF (ELEI.GT.XMAJ) THEN
C	         XMAJ = ELEI
C	         TIJ  = TIME
C            ENDIF
C	   ENDDO
C	   XMAX1(NS) = XMAJ
C---------------------------------------------------------------------

C-----CORRELACAO ENTRE OS MAXIMOS

         NPEAK = 0
	   NZERO = 0
	   CALL MEDIA(NSTEP,ZETA,XMEDIA)
	   CALL DESVIOP(NSTEP,ZETA,DESVS)
	   CALL SKEWNESS (NSTEP,ZETA,SKEW)
	   CALL KURTOSIS (NSTEP,ZETA,XKUR)
	   TSPM(NS,IJ) = XMEDIA
	   TSPD(NS,IJ) = DESVS
	   TSPS(NS,IJ) = SKEW
	   TSPK(NS,IJ) = XKUR
         DO K = 2, NSTEP-1
	      VA = ZETA(K-1)
	      VI = ZETA(K)
	      VS = ZETA(K+1) 
            IF (VI.GT.VA .AND. VI.GT.VS.AND.VI.GT.XMEDIA) THEN
	         NPEAK = NPEAK + 1
	         PEAK(NPEAK) = VI
            ENDIF
	      IF (VA.LT.XMEDIA.AND.VI.GT.XMEDIA) THEN
	         NZERO = NZERO + 1
	         NSTZ(NZERO) = K-1 
	      ENDIF
         ENDDO

C-----PICOS GLOBAIS

	   NPEAK = 0
         DO I = 1, NZERO-1
	      I1 = NSTZ(I)
	      I2 = NSTZ(I+1)
	      VMAX = -9999999999.D0
	      DO J = I1, I2, 1
	         VI = ZETA(J)
	         IF (VI.GT.VMAX) THEN
	            VMAX = VI
	         ENDIF
	      ENDDO
	      NPEAK = NPEAK + 1
	      PEAK(NPEAK) = VMAX
	   ENDDO

C--------PARAMETROS ESTATISTICOS

         IF(NPEAK.NE.0) THEN;CALL MEDIA(NPEAK,PEAK,XMP)
	   ELSE XMP=ZETA(NSTEP-1);ENDIF
	   IF(NPEAK.NE.0) THEN;CALL DESVIOP(NPEAK,PEAK,DPP)
	   ELSE XMP=0.01;ENDIF
	
	   XSOMA = 0.D0
	   DO I = 1, NPEAK-1
	      XSOMA = XSOMA + PEAK(I)*PEAK(I+1)
         ENDDO
	   XSOMA = XSOMA/DFLOAT(NPEAK-1)
	   CORR(NS)  = (XSOMA - XMP*XMP)/(DPP*DPP)

	   XSOMA = 0.D0
	   DO I = 1, NPEAK-2
	      XSOMA = XSOMA + PEAK(I)*PEAK(I+2)
         ENDDO
	   XSOMA = XSOMA/DFLOAT(NPEAK-2)
	   CORR2(NS)  = (XSOMA - XMP*XMP)/(DPP*DPP)

	   WRITE (6,50) NS, XMEDIA, DESVS, 
     *                DFLOAT(NZERO)/T,DFLOAT(NPEAK)/T,CORR(NS), 
     *                CORR2(NS), VMAX, NPEAK

C-----EXTREMOS 

	   NT3 = NPEAK*T3H/T
	   DO J = 1, NPEAK
		  VX1(J) = PEAK(J) 
	   ENDDO
         DO I = 1, NPEAK
	      CDF(I) = DFLOAT(I)/(DFLOAT(NPEAK)+1.D0)
         ENDDO

C--------WEIBULL TAIL
	   IF(NT3.EQ.0) NT3=1
	   IF(NPEAK.EQ.0) NPEAK=1

	   CALL SORT (NPEAK, VX1)
	   CALL WFIT3 (NPEAK,VX1,CDF,XK3B,XL3B,XU3B)
         WTM(NS,IJ) = (XL3B*((DLOG(DFLOAT(NT3)))**(1./XK3B)))	           

C--------WEIBULL MOMENTS

	   CALL MEDIA (NPEAK,VX1,XMX1)
	   CALL DESVIOP(NPEAK,VX1,DPX1)
	   CALL WFIT1 (XMX1,DPX1,XK1B,XL1B,XU1B,WMOMB)
	   WMM(NS,IJ) = (XL1B*((DLOG(DFLOAT(NT3)))**(1./XK1B)))

C--------WEIBULL 3-PARAMETROS

	   CALL SKEWNESS (NPEAK, VX1, SKX1)
	   CALL WFIT2 (XMX1,DPX1,SKX1,XK2B,XL2B,XU2B,W3P)
         W3M(NS,IJ)= XU2B+(XL2B*((DLOG(DFLOAT(NT3)))**(1./XK2B)))

C--------WEIBULL 3-PARAMETROS/KURTOSIS

	   CALL KURTOSIS (NPEAK, VX1, SKU1)
	   CALL WFIT4 (XMX1,DPX1,SKU1,XK4B,XL4B,XU4B,W3P)
         WKM(NS,IJ) = XU4B+(XL4B*((DLOG(DFLOAT(NT3)))**(1./XK4B)))

C--------WEIBULL POT

         IF (NPEAK.GE.4) THR = VX1((NPEAK*3)/4)
	   IF (NPEAK.LT.1) THR = VX1(1)
C--------UTILIZA 25% SUPERIOR DA AMOSTRA

	   NPT = 0
	   DO I = 1, NPEAK
	      IF (VX1(I).GE. THR) THEN
	         NPT = NPT + 1
	         VX2(NPT) = VX1(I)
	      ENDIF
	   ENDDO
	   NP3 = NPT*(T3H/T)
	   CALL MEDIA (NPT,VX2, XMT)
	   CALL DESVIOP (NPT,VX2, DPT)
	   CALL SKEWNESS (NPT,VX2, SKT)
	   CALL WFIT2 (XMT,DPT,SKT,XK2T,XL2T,XU2T,W3P)
         WPM(NS,IJ)= XU2T+(XL2T*((DLOG(DFLOAT(NP3)))**(1./XK2T)))

C--------HERMITE

         F0 = DFLOAT(NZERO)/T
         CALL HERMITE ( SKEW, XKUR, AMX1, AMX2  , AMX3,  1.D0)
	   CALL COMP_HER( AMX1, AMX2, AMX3, XMEDIA, DESVS, SKEW, 
     *                  XKUR, F0, VMT(NS,IJ))

C-----------------------------------------------------------------------

C--------L-MOMENT HERMITE

	LAMB1H = 0.D0
	LAMB2H = 0.D0
	TAU3H  = 0.D0
	TAU4H  = 0.D0
	   CALL SORT(NSTEP,ZETA)
	   CALL LMOMENTS(NSTEP,NSTEP,ZETA,LAMB1H,LAMB2H,TAU3H,TAU4H)

C-----------------------------------------------------------------------

C--------COEFICIENTES DE L-HERMITE

	GAMMAH = 0.D0
	BH = 0.D0
	CH = 0.D0
	KAPAH = 0.D0
	AMX3H = 0.D0
	AMX2H = 0.D0
	AMX1H = 0.D0

	TAU4GAUSS = 0.1226
	GAMMAH = TAU4H/TAU4GAUSS
	BH = (9.21*TAU3H)/(11.68-2.5*GAMMAH)
	CH = (GAMMAH-1)/(11.68-2.5*GAMMAH)
	KAPAH = (1.77*LAMB2H)/(1+2.5*CH)

C--------EXTREMO L-HERMITE

	   XN = F0*T3H
	   AUX1 = DSQRT(2.D0*LOG(XN))
	   U=AUX1
	   X = XMEDIA+KAPAH*(U+BH*(U*U-1)+CH*U*U*U)
	   VMTL(NS,IJ) = X

C--------TENTATIVA EM KURTOSIS------------------------------------------
C UTILIZADO COM BASE EM BIBLIOGRAFIA POREM NAO E TEORICO
C SE AJUSTOU BEM A UM TIPO DE RESPOSTA NO PAPER 2012
C
C	AKURT=-365.906*TAU4H*TAU4H*TAU4H+211.333*TAU4H*TAU4H+
C     *      2.385*TAU4H+0.190
C     CALL HERMITE ( SKEW, AKURT, AMX1, AMX2  , AMX3,  1.D0)
C	CALL COMP_HER( AMX1, AMX2, AMX3, XMEDIA, DESVS, SKEW, 
C     *               AKURT, F0, VMTL(NS))
C-----------------------------------------------------------------------

C--------L-MOMENT WEIBULL

	LAMB1 = 0.D0; A1 = 0.D0; XULT = 0.D0
	LAMB2 = 0.D0; A2 = 0.D0; XLLT = 0.D0
	TAU3  = 0.D0; A3 = 0.D0; XKLT = 0.D0
	TAU4  = 0.D0
	   CALL LMOMENTS(NPEAK,NPEAK,VX1,LAMB1,LAMB2,TAU3,TAU4)

C--------LOCATION PARAMETER

	XULT = LAMB1 + (5*LAMB2)/(TAU4-5*TAU3-1)

C--------SCALE PARAMETER

	A1 = 10/(TAU4-5*TAU3+4)
	IF (A1.GT.0) A2 = ((LOG10(A1)))/0.30103
	IF (A1.LE.0) A2 = 1
	XLLT = (LAMB1-XULT)/DGAMMA( A2 )

C--------SHAPE PARAMETER

	A3 = 5/(TAU4-5*TAU3+4)
	IF (A3.GT.0) XKLT = 0.30103 / ((LOG10(A3)))
	IF (A3.LE.0) XKLT = 1

C--------EXTREME L-MOMENT WEIBULL

      WLM(NS,IJ)= XULT+(XLLT*((DLOG(DFLOAT(NT3)))**(1./XKLT)))

C-----------------------------------------------------------------------

C--------L-MOMENT WEIBULL POT
	LAMB1 = 0.D0; A1 = 0.D0; XULPT = 0.D0
	LAMB2 = 0.D0; A2 = 0.D0; XLLPT = 0.D0
	TAU3  = 0.D0; A3 = 0.D0; XKLPT = 0.D0
	TAU4  = 0.D0

	   CALL LMOMENTS(NPT,NPEAK,VX2,LAMB1,LAMB2,TAU3,TAU4)

C--------LOCATION PARAMETER

	XULPT = LAMB1 + (5*LAMB2)/(TAU4-5*TAU3-1)

C--------SCALE PARAMETER

	A1 = 10/(TAU4-5*TAU3+4)
	IF (A1.GT.0) A2 = ((LOG10(A1)))/0.30103
	IF (A1.LE.0) A2 = 1
	XLLPT = (LAMB1-XULPT)/DGAMMA( A2 )

C--------SHAPE PARAMETER

	A3 = 5/(TAU4-5*TAU3+4)
	IF (A3.GT.0) XKLPT = 0.30103 / ((LOG10(A3)))
	IF (A3.LE.0) XKLPT = 1

C--------EXTREME L-MOMENT WEIBULL POT

      WLPM(NS,IJ)= XULPT+(XLLPT*((DLOG(DFLOAT(NP3)))**(1./XKLPT)))

	ENDDO
C     FINALIZA A ROTINA DE FORNCER OS 4 PARÂMETROS

C--------DESALOCA OS VETORES PARA VIABILIZAR ANÁLISE
	
	DEALLOCATE(NZETA,ZETA)
	DEALLOCATE(ELEV,VEL,ACEL,ELEV2,VEL2,AUX,AUXX)
	DEALLOCATE(WIND)

C--------TENTATIVA DE AJUSTE DA DIST. DOS PICOS (MADSEN) - TEORICO P BARRA SUBMERSA
C NAO APLICAVEL NA ANALISE DINAMICA - MANTIDO APENAS COMO HISTORICO DE TRAB ANTERIOR
C
C         XN3H = DFLOAT(NZERO)*(T3H/T)
C	   P3H = 1.D0 - (1.D0/XN3H)
C         FATOR = XKM*DSQRT(AREAS4)
C	   DO I = 1, NPEAK
C	      VX1(I) = PEAK(I)/FATOR
C	      CDF(I) = DFLOAT(I)/(DFLOAT(NPEAK+1))
C	   ENDDO
C        CALL SORT (NPEAK,VX1) 
C         CALL OPTIMIZE (NPEAK,VX1,CDF,XKOT(NS))
C
C
C--------CALCULO DO VALOR TEORICO PELO LIVRO - MADSEN
C
C	   XLIM = 1.D0/(2.D0*XKOT(NS))
C	   FCL = 1.D0 - DEXP(-0.5D0*XLIM*XLIM)
C	   IF (FEX.LE.FCL) THEN
C	      VMT(NS) = DSQRT(-2.D0*DLOG(1.D0-P3H))
C	   ELSE
C	      VMT(NS) = -(DLOG(1.D0-P3H))*2.D0*XK + (1.D0/(4.D0*XK))
C	   ENDIF	   
C         VMT(NS) = VMT(NS)*FATOR
C
C--------SEM COHECIMENTO DO FATOR
C
C	   DO I = 1, NPEAK
C	      VX1(I) = PEAK(I)
C	      CDF(I) = DFLOAT(I)/(DFLOAT(NPEAK+1))
C	   ENDDO
C        CALL SORT (NPEAK,VX1)
C
C         CALL WFIT5(NPEAK,VX1,CDF, ALFA, P0)
C
C         CALL WFIT6(NPEAK,VX1,CDF, ALFA, P0)
C
C	   FCL = 1.D0 - DEXP(-0.5D0*P0*P0/(ALFA*ALFA))
C	   IF (FEX.LE.FCL) THEN
C	      VMT(NS) = DSQRT(-2.D0*ALFA*ALFA*DLOG(1.D0-P3H))
C	   ELSE
C	      VMT(NS) = (-(DLOG(1.D0-P3H))*ALFA*ALFA/P0) + (P0/2.d0)
C	   ENDIF	   

C-----FINALIZA A SIMULAÇÃO ESPECIFICA

	DEALLOCATE (VX1,VX2,CDF,NSTZ,PEAK)

	ENDDO

50    FORMAT (//,T5,'STATISTICS OF THE SIMULATION NO.      = ',I5,//,
     *           T5,'MEAN VALUE (TIME HISTORY)             = ',E12.5,/ 
     *           T5,'STANDARD DEV. (TIME HISTORY)          = ',E12.5,/,
     *           T5,'ZERO UPCROSSING FREQ. (TIME HISTORY)  = ',E12.5,/,
     *           T5,'PEAKS FREQUENCY (TIME HISTORY)        = ',E12.5,/,
     *           T5,'CORR. BETWEEN TWO SUCESSIVE PEAKS     = ',E12.5,/,
     *           T5,'CORR. BETWEEN TWO NON-SUCESSIVE PEAKS = ',E12.5,/,
     *           T5,'MAXIMUM TIME HISTORY VALUE            = ',E12.5,/,
     *           T5,'NUMBER OF TIME-SERIES PEAKS           = ',I12,//)

C-----ZERA OS RESULTADOS DAS SIMULACOES QUE NAO CONVERGIRAM
C      DO I = 1, NSIMUL
C	IF (TSP(I,2).GT.0.70E+05) THEN
C	TSP(I,1)=0.D0;TSP(I,2)=0.D0;TSP(I,3)=0.D0;TSP(I,4)=0.D0
C	WTM(I,IJ)=0.D0;WMM(I,IJ)=0.D0;W3M(I,IJ)=0.D0;WKM(I,IJ)=0.D0
C      WPM(I,IJ)=0.D0;VMT(I,IJ)=0.D0;WLM(I,IJ)=0.D0;WLPM(I,IJ)=0.D0
C      VMTL(I,IJ)=0.D0;XMAX1(I)=0.D0
C	ENDIF
C	ENDDO

	DO IJ = 1,4
C	PARA IMPRIMIR TODOS OS PARÂMETROS
	WRITE(6,*);WRITE(6,*)
	IF(IJ.EQ.1)THEN;WRITE(6,*);WRITE(6,*)'PARÂMETRO DE ANÁLISE';ENDIF
	IF(IJ.EQ.2)THEN;WRITE(6,*);WRITE(6,*)'ESFORÇO NORMAL NA BASE';ENDIF
	IF(IJ.EQ.3)THEN;WRITE(6,*);WRITE(6,*)'ESFORÇO CORTANTE NA BASE';ENDIF
	IF(IJ.EQ.4)THEN;WRITE(6,*);WRITE(6,*)'MOMENTO FLETOR  NA BASE';ENDIF
	
C-----PROCESSANDO OS MAXIMOS

	DO II = 1,NS-1
	XMAX11(II)=XMAX1(II,IJ)
	ENDDO

      CALL MEDIA (NSIMUL, XMAX11, XMM(IJ))
	CALL DESVIOP (NSIMUL, XMAX11, DPM(IJ))

      ALFAA(IJ) = PI/(DPM(IJ)*DSQRT(6.D0))
	XMPVA(IJ) = XMM(IJ) - 0.5772D0/ALFAA(IJ)

C-----FAZENDO UM BOOTSTRAP---------------
C
C	DELTA = 1.D0/DFLOAT(NSIM)
C      DO IB = 1, NB
C	   DO J = 1, NSIM
C	      CALL DRNUN(1,UI)
C	      LL = IDINT(UI/DELTA)+1
C	      IF (LL.GT.NSIM) LL = NSIM
C		  VX1(J) = XMAX1(LL) 
C	   ENDDO
C        CALL MEDIA (NSIMUL, VX1, XMB)
C	   CALL DESVIOP (NSIMUL, VX1, DPB)
C
C       ALB = PI/(DPB*DSQRT(6.D0))
C	  VMP(IB) = XMB - 0.5772D0/ALB
C	ENDDO
C	CALL SORT(NB,VMP)
C	CALL MEDIA(NB,VMP,XMB)
C	CALL DESVIOP(NB,VMP,DPB)
C	VI = VMP(ICI)
C	VS = VMP(ICS)
C-----------------------------------------

C-----ESCREVENDO MEDIA E D.P. DOS MAXIMOS

      WRITE(6,61)XMM(IJ),DPM(IJ),XMPVA(IJ)
61    FORMAT(//,T5,'SIMULATION RESULTS',//
     *          T5,'EXTREME EXPECTED VALUE      = ',F12.5,/,
     *          T5,'EXTREME STANDARD DEVIATION  = ',F12.5,/,
     *          T5,'EXTREME MOST PROBABLE VALUE = ',F12.5,//)

      CALL MEDIA(NSIMUL,TSPM(1,IJ),XMM(IJ))
	CALL DESVIOP(NSIMUL,TSPM(1,IJ),XDM(IJ))
      CALL MEDIA(NSIMUL,TSPD(1,IJ),XMD(IJ))
	CALL DESVIOP(NSIMUL,TSPD(1,IJ),XDD(IJ))
      CALL MEDIA(NSIMUL,TSPS(1,IJ),XMS(IJ))
	CALL DESVIOP(NSIMUL,TSPS(1,IJ),XDS(IJ))
      CALL MEDIA(NSIMUL,TSPK(1,IJ),XMK(IJ))
	CALL DESVIOP(NSIMUL,TSPK(1,IJ),XDK(IJ))
      CALL MEDIA(NSIMUL,WTM(1,IJ),XM1(IJ))
	CALL DESVIOP(NSIMUL,WTM(1,IJ),XD1(IJ))
      CALL MEDIA(NSIMUL,WMM(1,IJ),XM2(IJ))
	CALL DESVIOP(NSIMUL,WMM(1,IJ),XD2(IJ))
      CALL MEDIA(NSIMUL,W3M(1,IJ),XM3(IJ))
	CALL DESVIOP(NSIMUL,W3M(1,IJ),XD3(IJ))
      CALL MEDIA(NSIMUL,WKM(1,IJ),XM4(IJ))
	CALL DESVIOP(NSIMUL,WKM(1,IJ),XD4(IJ))
      CALL MEDIA(NSIMUL,WPM(1,IJ),XM5(IJ))
	CALL DESVIOP(NSIMUL,WPM(1,IJ),XD5(IJ))
      CALL MEDIA(NSIMUL,VMT(1,IJ),XM6(IJ))
	CALL DESVIOP(NSIMUL,VMT(1,IJ),XD6(IJ))
	CALL MEDIA(NSIMUL,WLM(1,IJ),XM7(IJ))
	CALL DESVIOP(NSIMUL,WLM(1,IJ),XD7(IJ))
	CALL MEDIA(NSIMUL,WLPM(1,IJ),XM8(IJ))
	CALL DESVIOP(NSIMUL,WLPM(1,IJ),XD8(IJ))
	CALL MEDIA(NSIMUL,VMTL(1,IJ),XM9(IJ))
	CALL DESVIOP(NSIMUL,VMTL(1,IJ),XD9(IJ))

      WRITE(6,72) T3H/3600
72    FORMAT(//,5X,'TIME SERIES STATISTICS',//,
     *          90X,G1.1,' H EXTREME ESTIMATORS',/,
     *          5X,'TIME SERIES #',5X,'MEAN VALUE',
     *          5X,'STD. DEV.',6X,'SKEWNESS',6X,'KURTOSIS',
     *          3X,'WEIBULL-TAIL',3X,'WEIBULL-MOM.',
     *          3X,'WEIBULL-3PSK',3X,'WEIBULL-3PKU',
     *          3X,'WEIBULL-POT',3X,'HERMITE',3X,'WEIBULL-LMOM',3X,
     *          'WEIBULL-POT-LMOM',3X,'HERMITE-LMOM',/)
      DO I = 1, NSIMUL
      WRITE(6,73)I,TSPM(I,IJ),TSPD(I,IJ),TSPS(I,IJ),TSPK(I,IJ),WTM(I,IJ)
     *,WMM(I,IJ),W3M(I,IJ),WKM(I,IJ),WPM(I,IJ),VMT(I,IJ),WLM(I,IJ)
     *,WLPM(I,IJ),VMTL(I,IJ)
	ENDDO
	WRITE(6,74)XMM(IJ),XMD(IJ),XMS(IJ),XMK(IJ),XM1(IJ),XM2(IJ),XM3(IJ)
     *            ,XM4(IJ),XM5(IJ),XM6(IJ),XM7(IJ),XM8(IJ),XM9(IJ)
	WRITE(6,75)XDM(IJ),XDD(IJ),XDS(IJ),XDK(IJ),XD1(IJ),XD2(IJ),XD3(IJ)
     *            ,XD4(IJ),XD5(IJ),XD6(IJ),XD7(IJ),XD8(IJ),XD9(IJ)
	
	ENDDO
C	FINALIZA O LOOP DA ESCOLHA DOS 4 PARÂMETROS

73    FORMAT(5X,I7,10X,F12.5,13(2X,F12.5))
74    FORMAT(//,5X,'MEAN     ',8X,F12.5,13(2X,F12.5))
75    FORMAT(5X,'STD. DEV.',8X,F12.5,13(2X,F12.5))

	DEALLOCATE(ISE,XMAX1,CORR,CORR2,TSPM,WTM,WMM,W3M,WPM,WKM)
	DEALLOCATE(WLM,WLPM,XKOT,VMT,VMTL,TSPD,TSPS,TSPK)
	DEALLOCATE(AN,WN,FTN,ANA,FTA,BN,BP,WCJ,FTJ,YJ)

	CLOSE (5, STATUS='DELETE')
	CLOSE (1, STATUS='DELETE')	
	STOP 'OK'
C
      END
      SUBROUTINE HARRIS ( VR, Cmi, Lr, W, SH )
C**********************************************************************
C*                                                                    *
C*    FUNCTION  : HARRIS                                              *
C*                                                                    *
C*    OBJETIVO :  FORNECE A ORDENADA NO ESPECTRO DE HARRIS            *
C*                          PARA UMA DETERMINADA FREQUENCIA           *
C*                                                                    *
C*                                                                    *
C*                                                                    *
C*    CODIFICADO POR :                                                *
C*                                                                    *
C*                                                                    *
C*                                                                    *
C**********************************************************************
C                                                                     -
C   PARAMETROS :                                                      -
C                                                                     -
C                                                                     -
C----------------------------------------------------------------------
C
      IMPLICIT REAL*8 (A-H,O-Z)
	REAL*8 VR, Cmi, Lr, W, SH, DIV

	  DIV=(2+(Lr*W/(2*3.14159*VR))*(Lr*W/(2*3.14159*VR)))**0.833
        SH = (4*Cmi*VR*Lr)/DIV

      RETURN
      END
      SUBROUTINE HERMITE (XSK, XKU, A1, A2, A3 ,VM)
	IMPLICIT REAL*8 (A-H,O-Z)
C-------------------------------------------------------------
C     HERMITE : SUBROTINA P/ CALCULO DOS COEF. DOS POL. DE
C               HERMITE USANDO NEWTON-RAPHSON
C
C
C     PARAMETROS : XSK - COEF. DE SKEWNESS
C                  XKU - COEF. DE KURTOSIS
C
C                  A1, A2, A3 - COEF. DO POL.
C
C                  VM - COD. MAXIMO(1.0)/MINIMO(-1)
C
C     AUTOR: SAGRILO (08/2000) 
C
C-------------------------------------------------------------
      DIMENSION A(3,3), B(3), XA(3)
	INTEGER FOUT
	CHARACTER*6 TITULO
	TOL = 0.000001D0
	ITER = 0
	NITER = 100
	FOUT = 6
C
      IF (VM.LT.0.D0) TITULO='MINIMA'
	IF (VM.GT.0.D0) TITULO='MAXIMA' 
	XSD = 1.000D0
C
C-----SOLUCAO EXATA DO SIST. NAO LINEAR
C
C
C-----COEF. H4
C
      IF ((1.D0+1.5D0*(XKU-3.D0)).GT.0.D0) THEN
         H4  = (DSQRT(1.D0+1.5D0*(XKU-3.D0))-1.D0)/18.D0
	ELSE
	   H4 = 0.D0
      ENDIF
C
C-----COEF.H3
C
	H3 = XSK/(6.D0*(1.D0+6.D0*H4))
C
C-----COEF. KAPPA
C
      XKP = 1.D0/(DSQRT(1.D0+2.D0*H3*H3+6.D0*H4*H4))
C
      XA(1) = XKP
	XA(2) = XKP*H3
	XA(3) = XKP*H4
C
C      WRITE(*,*) ' *** HERMITE POLYNOMIALS ANALYSIS *** ' 
100   CONTINUE
C
C-----TESTA O NUMERO DE ITERACOES
C    
      IF(ITER.GT.NITER) THEN
	  WRITE(FOUT,101) NITER
	  A1 = 0.0D0
	  A2 = 0.0D0
	  A3 = 0.0D0
	  RETURN
	ENDIF
101   FORMAT(//,5X,'HERMITE POLYNOMIALS' ,/,
     *          5X,'CONVERGENCE NOT REACHED IN ',I5, 'ITERACTIONS',/,
     *          5X,'EXECUTION STOPPED')
C
C-----AVALIACAO DAS FUNCOES
C
      F1 = XA(1)*XA(1)+2.D0*XA(2)*XA(2)+6.D0*XA(3)*XA(3) - XSD
	F2 = 8.D0*XA(2)*XA(2)*XA(2)+36.D0*XA(1)*XA(2)*XA(3)+
     *     108.D0*XA(2)*XA(3)*XA(3)+6.D0*XA(2)*XA(1)*XA(1) - XSK
      F3 = 60.D0*XA(2)**4.0+2232.D0*XA(2)*XA(2)*XA(3)*XA(3)+
     *     576.D0*XA(2)*XA(2)*XA(3)*XA(1)+24.D0*XA(3)*XA(1)**3.D0+
     *     252.D0*XA(1)*XA(1)*XA(3)*XA(3)+60.D0*XA(1)*XA(1)*XA(2)*XA(2)
     *    +1296.D0*XA(1)*XA(3)**3.D0+3348.D0*XA(3)**4.D0+
     *     3.D0*XA(1)**4.D0 - XKU 
C
      B(1) = -F1
	B(2) = -F2
	B(3) = -F3
C
C-----DERIVADAS OU JACOBIANO
C
	A(1,1) =  2.D0*XA(1)
	A(1,2) =  4.D0*XA(2)
	A(1,3) = 12.D0*XA(3)
C
      A(2,1) = 36.D0*XA(2)*XA(3)+12.D0*XA(2)*XA(1)
	A(2,2) = 24.D0*XA(2)*XA(2)+36.D0*XA(3)*XA(1) +
     *         108.D0*XA(3)*XA(3)+6.D0*XA(1)*XA(1)
      A(2,3) = 36.D0*XA(1)*XA(2)+216.D0*XA(2)*XA(3)
C
	A(3,1) = 576.D0*XA(2)*XA(2)*XA(3)+72.D0*XA(1)*XA(1)*XA(3)+
     *         504.D0*XA(1)*XA(3)*XA(3)+120.D0*XA(1)*XA(2)*XA(2)+
     *         1296.D0*XA(3)**3.D0+12.D0*XA(1)**3.D0
      A(3,2) = 240.D0*XA(2)**3.D0+4464.D0*XA(2)*XA(3)*XA(3)+
     *         1152.D0*XA(1)*XA(2)*XA(3)+120.D0*XA(1)*XA(1)*XA(2)
	A(3,3) = 4464.D0*XA(2)*XA(2)*XA(3)+576.D0*XA(2)*XA(2)*XA(1)+
     *         24.D0*XA(1)**3.D0+504.D0*XA(1)*XA(1)*XA(3)+
     *         3888.D0*XA(1)*XA(3)*XA(3)+13392.D0*XA(3)**3.D0
C
	CALL SOLVE (A, B, 3, D)
	IF (D.LT.0.0D0) THEN
	   WRITE (FOUT,129)
	ENDIF
129   FORMAT(5X,'*** WARNING: SINGULAR MATRIX IN HERMITE DECOMPOSITION') 
C
	ER = 0.D0
	XT = 0.D0
	DO I = 1, 3
	   ER = ER + (B(I))**2.D0
	   XA(I) = XA(I)+B(I)
	   XT = XT + XA(I)*XA(I)
	ENDDO
	XTOL = DSQRT(ER/XT)
	ITER = ITER + 1
C	WRITE(FOUT,102)ITER,XTOL,TOL
C	WRITE(*,102)ITER,XTOL,TOL
102   FORMAT(1X,'HERMITE ITER = ',I3,' TOLI = ',G13.7,' TOL = ',G13.7) 
	IF (XTOL.GT.TOL) GOTO 100
	WRITE(FOUT,103) TITULO, 0.D0,(XA(I),I=1,3)
103   FORMAT(//,T1 ,80('-'),/,
     *          T10,'HERMITE POLYNOMIALS COEFFICIENTS : ',A6,/,
     *          T1 ,80('-'),//,
     *          T10,'A0 =  ', G12.5E3,/,
     *          T10,'A1 =  ', G12.5E3,/,
     *          T10,'A2 =  ', G12.5E3,/,
     *          T10,'A3 =  ', G12.5E3 )
C
C-----FIM SOLUCAO EXATA
C
C
C----SAIDA DA ROTINA
C
	A1 = XA(1)
	A2 = XA(2)
	A3 = XA(3)
C
	RETURN
	END
C***********************************************************************
      SUBROUTINE  JACOB (A,B,VEC,EIGN,EIGO,N,IOUT,NP)
C
C***********************************************************************
C*                                                                     *
C*    FINALIDADE :                                                     *
C*    SOLUCAO DO PROBLEMA DE AUTOVALOR PELO METODO DE JACOBI           *
C*                                                                     *
C*    PARAMETROS :                                                     *
C*    A    :  MATRIZ DE RIGIDEZ                                        *
C*    B    :  MATRIZ DE MASSA                                          *
C*    VEC  :  AUTOVETORES DO PROBLEMA REDUZIDO                         *
C*    EIGN :  AUTOVALORES DO PROBLEMA REDUZIDO                         *
C*    EIGO :  VETOR DE TRABALHO                                        *
C*    N    :  DIMENSAO DO PROBLEMA                                     *
C*    IOUT :  UNIDADE DE ARQ. SAIDA                                    *
C*    NP   :  NÚMERO DE GRAUS DE LIBERDADE DO PROBLEMA                 *
C*                                                                     *
C***********************************************************************
C
      DOUBLE PRECISION  A,AUX1,AUX2,AUX3,AUX4,AUX5,AUX6,B,CHECK,D1,D2,
     #                  DEN,EIGN,EIGO,EPSA,EPSB,EPTOLA,EPTOLB,SQCH,
     #                  THRES,TOLJAC,VEC
      LOGICAL  CONVG
      DIMENSION  A(NP,NP),B(NP,NP),EIGN(NP),EIGO(NP),VEC(NP,NP)
C
C
      NSMAX  = 15
      TOLJAC = 1.0D-14
C
C     ZERAGEM DO VETOR  VEC
C
      DO 001 I=1,N
      DO 001 J=1,N
      VEC(I,J)=0.0D0
  001 CONTINUE
C
      DO 010 I = 1,N
         EIGO(I) = A(I,I) / B(I,I)
         EIGN(I) = EIGO(I)
         VEC(I,I) = 1.0D0
  010 CONTINUE
      IF ( N .EQ. 1 )   RETURN
C
C     CICLO ITERATIVO ("VARREDURAS")
C
      DO 020 ISWEEP = 1,NSMAX
C
         THRES = ( 0.01**ISWEEP ) ** 2
C
         DO 030 I = 1,N-1
            DO 040 J = I+1,N
C
               AUX1 = A(I,J) * A(I,J)
               AUX2 = A(I,I) * A(J,J)
               EPTOLA = DABS ( AUX1 / AUX2 )
               AUX1 = B(I,J) * B(I,J)
               AUX2 = B(I,I) * B(J,J)
               EPTOLB = AUX1 / AUX2
C
               IF ((EPTOLA .GE. THRES) .OR. (EPTOLB .GE. THRES))   THEN
C
C                 ELEMENTOS DA MATRIZ DE ROTACAO
C
                  AUX1 = A(J,J) * B(I,J) - B(J,J) * A(I,J)
                  AUX2 = A(I,I) * B(I,J) - B(I,I) * A(I,J)
                  AUX4 = A(I,I) * B(J,J) - A(J,J) * B(I,I)
                  CHECK = ( AUX4 * AUX4 + 4.0 * AUX1 * AUX2 ) / 4.0
                  IF ( CHECK .LE. 0.0D0 )   THEN
                     WRITE (IOUT,2500)  ISWEEP
                     STOP
                  END IF
                  SQCH = DSQRT ( CHECK )
                  D1 = AUX4 / 2.0 + SQCH
                  D2 = AUX4 / 2.0 - SQCH
                  DEN = D1
                  IF ( DABS(D2) .GT. DABS(D1) )   DEN = D2
                  IF ( DEN .EQ. 0.0D0 )   THEN
                     AUX1 = 0.0D0
                     AUX2 = - A(I,J) / A(J,J)
                  ELSE
                     AUX1 = AUX1 / DEN
                     AUX2 = - AUX2 / DEN
                  END IF
C
C                 ROTACAO GENERALIZADA
C
                  IF ( N .NE. 2 )   THEN
                     KA = I + 1
                     KB = I - 1
                     LA = J + 1
                     LB = J - 1
                     IF ( KB .GE. 1 )   THEN
                        DO 050 K = 1,KB
                           AUX3 = A(K,I)
                           AUX4 = B(K,I)
                           AUX5 = A(K,J)
                           AUX6 = B(K,J)
                           A(K,I) = AUX3 + AUX2 * AUX5
                           B(K,I) = AUX4 + AUX2 * AUX6
                           A(K,J) = AUX5 + AUX1 * AUX3
                           B(K,J) = AUX6 + AUX1 * AUX4
  050                   CONTINUE
                     END IF
                     IF ( LA .LE. N )   THEN
                        DO 060 K = LA,N
                           AUX3 = A(I,K)
                           AUX4 = B(I,K)
                           AUX5 = A(J,K)
                           AUX6 = B(J,K)
                           A(I,K) = AUX3 + AUX2 * AUX5
                           B(I,K) = AUX4 + AUX2 * AUX6
                           A(J,K) = AUX5 + AUX1 * AUX3
                           B(J,K) = AUX6 + AUX1 * AUX4
  060                   CONTINUE
                     END IF
                     IF ( KA .LE. LB )   THEN
                        DO 070 K = KA,LB
                           AUX3 = A(I,K)
                           AUX4 = B(I,K)
                           AUX5 = A(K,J)
                           AUX6 = B(K,J)
                           A(I,K) = AUX3 + AUX2 * AUX5
                           B(I,K) = AUX4 + AUX2 * AUX6
                           A(K,J) = AUX5 + AUX1 * AUX3
                           B(K,J) = AUX6 + AUX1 * AUX4
  070                   CONTINUE
                     END IF
                  END IF
C
                  AUX5 = A(J,J)
                  AUX6 = B(J,J)
                  A(J,J) = AUX5 + 2*AUX1*A(I,J) + AUX1*AUX1*A(I,I)
                  B(J,J) = AUX6 + 2*AUX1*B(I,J) + AUX1*AUX1*B(I,I)
                  A(I,I) = A(I,I) + 2*AUX2*A(I,J) + AUX2*AUX2*AUX5
                  B(I,I) = B(I,I) + 2*AUX2*B(I,J) + AUX2*AUX2*AUX6
                  A(I,J) = 0.0D0
                  B(I,J) = 0.0D0
C
C                 ATUALIZACAO DOS AUTOVETORES
C
                  DO 080 K = 1,N
                     AUX3 = VEC(K,I)
                     AUX4 = VEC(K,J)
                     VEC(K,I) = AUX3 + AUX2 * AUX4
                     VEC(K,J) = AUX4 + AUX1 * AUX3
  080             CONTINUE
C
               END IF
C
  040       CONTINUE
  030    CONTINUE
C
         DO 090 I = 1,N
            EIGN(I) = A(I,I) / B(I,I)
  090    CONTINUE
C
C        VERIFICACAO DA CONVERGENCIA
C
         CONVG = .TRUE.
         DO 100 I = 1,N
            IF (DABS(EIGO(I)-EIGN(I)) .GT. TOLJAC*EIGO(I)) CONVG=.FALSE.
  100    CONTINUE
C
         IF ( CONVG )   THEN
            THRES = TOLJAC ** 2
            DO 110 I = 1,N-1
               DO 120 J = I+1,N
                  AUX1 = A(I,J) * A(I,J)
                  AUX2 = A(I,I) * A(J,J)
                  EPSA = DABS(AUX1/AUX2)
                  AUX1 = B(I,J) * B(I,J)
                  AUX2 = B(I,I) * B(J,J)
                  EPSB = AUX1 / AUX2
                  IF ((EPSA.GE.THRES).AND.(EPSB.GE.THRES)) CONVG=.FALSE.
  120          CONTINUE
  110       CONTINUE
         END IF
C
         IF ( (CONVG) .OR. (ISWEEP.EQ.NSMAX) )   THEN
            DO 130 I = 1,N
               DO 140 J = I,N
                  B(J,I) = B(I,J)
                  A(J,I) = A(I,J)
  140          CONTINUE
  130       CONTINUE
C         ARRANGE EIGENVALUES IN ASCENDING ORDER
         IS=1
         DO WHILE (IS.GT.0)
         IS=0
           DO 360 I=1,N-1
           EE1=DABS(EIGN(I))
           EE2=DABS(EIGN(I+1))
           IF(EE2.LT.EE1)   THEN
              IS=IS+1                                                           00256900
              EIGVT=EIGN(I+1)
              EIGN(I+1)=EIGN(I)
              EIGN(I)=EIGVT
              BT=B(I+1,I+1)
              B(I+1,I+1)=B(I,I)
              B(I,I)=BT
              DO 370 K=1,N
              RT=VEC(K,I+1)
              VEC(K,I+1)=VEC(K,I)
  370         VEC(K,I)=RT
           END IF
  360      CONTINUE
         END DO
            RETURN
         END IF
C
         DO 150 I = 1,N
            EIGO(I) = EIGN(I)
  150    CONTINUE
C
  020 CONTINUE
C
 2500 FORMAT (/,1X,132('.'),/1X,
     #       'EXECUCAO INTERROMPIDA (SUBROTINA JACOBI)',/,1X,
     #       'MATRIZES NAO POSITIVAS DEFINIDAS NA VARREDURA',I4)
C

      END
      SUBROUTINE JONSWAP ( HS, TZ, W, SP )
C**********************************************************************
C*                                                                    *
C*    FUNCTION  : JONSWAP                                             *
C*                                                                    *
C*    OBJETIVO :  FORNECE A ORDENADA NO ESPECTRO DE JONSWAP           *
C*                PARA UMA DETERMINADA FREQUENCIA                     *
C*                                                                    *
C*                                                                    *
C*                                                                    *
C*    CODIFICADO POR :                                                *
C*                                                                    *
C*                                                                    *
C*                                                                    *
C**********************************************************************
C                                                                     -
C   PARAMETROS :                                                      -
C                                                                     -
C                                                                     -
C----------------------------------------------------------------------
C
      IMPLICIT REAL*8 (A-H,O-Z)


! GERACAO DO ESPECTRO DE ONDA JONSWAP

	PI = DACOS(-1.0D0)
      B = (( (2.0D0*PI)/TZ )**4.0D0)/ PI
      A = ( B*(HS**2.0D0) ) / 4.0D0
C
      AUX1 = A / (W**5)
      AUX2 = -B / (W**4)
      IF (AUX2.GT.-30) THEN
        SPP = AUX1 * (DEXP(AUX2))
      ELSE
        SPP = 0.0D0
      ENDIF

	C = 1.525
	GAMA = 3.3
	F0=(2.0D0*PI)/TZ
	
	SP = 1E-20
          
	    IF (W.LE.F0) THEN
	    SIGMA = 0.07
	    ELSE
		SIGMA = 0.09
		END IF
      
	AUX3 = (W/F0)-1
	SP = (1/C)*SPP*DEXP(LOG(GAMA)*DEXP(-(AUX3**2)/(2*SIGMA**2)))

      RETURN
      END
	SUBROUTINE KURTOSIS (N,V,SK)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     SKEWNESS: CALCULA O COEF. DE CURSTOSE DE UM CONJUNTO DE PONTOS
C     AUTOR: SAGRILO (12/05/98)
C
C     PARAMETROS:
C
C                N  - No. DE PONTOS
C                V  - VETOR COM OS N PONTOS
C                SK - COEFIECIENTE DE ASSIMETRIA
C
C----------------------------------------------------------------------
	DIMENSION V(1)
C
C-----REMOVE OS ZEROS DO CÁLCULO
      M=N
	DO I = 1, N
	   IF (V(I).EQ.0.D0) THEN
	   M=M-1
         ENDIF
	ENDDO
C--------------------------------

      CALL DESVIOP(N,V,DP)
	CALL MEDIA(N,V,XM)
	SK = 0.0D0
	DO I = 1, N
	   SK = SK + (V(I)-XM)**4
	ENDDO
	XN  = DFLOAT(M)
	SK = SK/XN
	IF (DP.GT.0.D0) THEN
	   SK = SK/(DP**4)
	ELSE
	   SK = 0.D0
	ENDIF
C
	RETURN
	END
      SUBROUTINE LMOMENTS (N,M,V,LAMB1,LAMB2,TAU3,TAU4)
	IMPLICIT REAL*8  (A-H,O-Z)
	REAL(8),ALLOCATABLE:: F(:)
	REAL*8 LAMB1,LAMB2,LAMB3,LAMB4,TAU3,TAU4

	DIMENSION V(1)

	ALLOCATE (F(M))

	LAMB1 = 0.D0
	LAMB2 = 0.D0
	LAMB3 = 0.D0
	LAMB4 = 0.D0
	TAU3  = 0.D0
	TAU4  = 0.D0

C
C ------LAMBDA 1
C
	X = 0.0D0
	DO I = 1, N
	   X = X + V(I)
	ENDDO
	LAMB1 = X/DFLOAT(N)

C
C ------LAMBDA 2
C
	F = 0.0D0
	DO I = 1, N
	   F(I) = (I-0.4)/(N+0.2)
	ENDDO

	Y = 0.0D0
	DO I = 1, N
	   Y = Y + V(I)*(2*F(I)-1)
	ENDDO
	LAMB2 = Y/DFLOAT(N)

C
C ------LAMBDA 3
C

	W = 0.0D0
	DO I = 1, N
	   W = W + V(I)*(6*(F(I)**2)-6*F(I)+1)
	ENDDO
	LAMB3 = W/DFLOAT(N)

C
C ------LAMBDA 4
C

	Z = 0.0D0
	DO I = 1, N
	   Z = Z + V(I)*(20*(F(I)**3)-30*(F(I)**2)+12*F(I)-1)
	ENDDO
	LAMB4 = Z/DFLOAT(N)

C
C ------TAU 3
C
	TAU3 = LAMB3/LAMB2

C
C ------TAU 4
C
	TAU4 = LAMB4/LAMB2

	RETURN
	END
      SUBROUTINE MEDIA (N,V,XM)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     MEDIA: CALCULA A MEDIA DE UM CONJUNTO DE PONTOS
C     AUTOR: SAGRILO (12/05/98)
C
C     PARAMETROS:
C
C                N  - No. DE PONTOS
C                V  - VETOR COM OS N PONTOS
C                XM - VALOR MEDIO
C
C----------------------------------------------------------------------
	DIMENSION V(1)
C
C-----REMOVE OS ZEROS DO CÁLCULO
      M=N
	DO I = 1, N
	   IF (V(I).EQ.0.D0) THEN
	   M=M-1
         ENDIF
	ENDDO
C--------------------------------

	X = 0.0D0
	DO I = 1, N
	   X = X + V(I)
	ENDDO
	XM = X/DFLOAT(M)
C
	RETURN
	END
C*-----------------------------------------------------------------------
      SUBROUTINE MKMODAL(VEC,SG,MG,NGL,NMV,VMMOD,VKMOD,NNO)                      
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
 	IMPLICIT NONE
	INTEGER  NGL,I,J,K,L,NMV,NNO
      REAL*8   VEC(NGL,NGL),VEC1(NGL,NGL),SG(NGL,NGL),MG(NGL,NGL)
	REAL*8   A(NMV,NGL),MMOD(NMV,NMV),KMOD(NMV,NMV)
	REAL*8   VMMOD(NMV),VKMOD(NMV)

	A=0.D0
	VEC1=0.D0
	MMOD=0.D0
	KMOD=0.D0
	VKMOD=0.D0
	VMMOD=0.D0

* OBTÉM A TRANSPOSTA DA MATRIZ DE MODOS
      DO I = 1,NGL
	  DO J = 1,NGL
	    VEC1(I,J)=VEC(J,I)
	  END DO
	END DO

* PRÉ MULTIPLICA A MATRIZ DE MODOS TRANSPOSTA PELA MATRIZ DE MASSA
	DO I = 1,NMV
	  DO J = 1,NGL
	    DO K = 1,NGL
		  A(I,J) = A(I,J) + VEC1(I,K)*MG(K,J)
		END DO
	  END DO
	END DO

* MULTIPLICA A MATRIZ DE MASSA PELA MATRIZ DE MODOS E OBTEM A
* MATRIZ DE MASSA MODAL
	DO I = 1,NMV
	  DO J = 1,NMV
	    DO K = 1,NGL
		  MMOD(I,J) = MMOD(I,J) + A(I,K)*VEC(K,J)
		END DO
	  END DO
	END DO

* OBTÉM O VETOR REPRESENTANTE DA DIAGONAL DA MASSA MODAL
	DO I = 1,NMV
	  VMMOD(I) = MMOD(I,I)
	END DO	

	A=0.

* PRÉ MULTIPLICA A MATRIZ DE MODOS TRANSPOSTA PELA MATRIZ DE RIGIDEZ
	DO I = 1,NMV
	  DO J = 1,NGL
	    DO K = 1,NGL
		  A(I,J) = A(I,J) + VEC1(I,K)*SG(K,J)
		END DO
	  END DO
	END DO

* MULTIPLICA A MATRIZ DE RIGIDEZ PELA MATRIZ DE MODOS
	DO I = 1,NMV
	  DO J = 1,NMV
	    DO K = 1,NGL
		  KMOD(I,J) = KMOD(I,J) + A(I,K)*VEC(K,J)
		END DO
	  END DO
	END DO

* OBTÉM O VETOR REPRESENTANTE DA DIAGONAL DA RIGIDEZ MODAL
	DO I = 1,NMV
	  VKMOD(I) = KMOD(I,I)
	END DO	
	
      END
      SUBROUTINE MODAL (VEC,EIGO,EIGN,NGL,NMV,X1,Y1,NO,NEL,NNO,X,Y)

	IMPLICIT NONE
	INTEGER   I,J
	INTEGER   NGL,NMV
	REAL*8    VEC,EIGO,EIGN
	DIMENSION VEC(NGL,NGL),EIGO(NGL),EIGN(NGL)
	REAL*8    X1(NGL),Y1(NGL),U(NGL),X(NGL),Y(NGL)
	INTEGER   NNO,NEL,NO
	REAL*8    MA(NGL,NGL),CONT,CONT1

      WRITE(2,*)
	WRITE(2,*)
	WRITE(2,*) '     ************************************************
     &***************'
	WRITE(2,*) '     *                                               
     &              *'
		WRITE(2,*) '     *                    DINÂMICA ESTRUTURAL                
     &         *'
	WRITE(2,*) '     *                                               
     &              *'
	WRITE(2,*) '     ************************************************
     &***************'

* ESCREVE O NUMERO TOTAL DE MODOS DE VIBRAÇÃO DADO PELO USUARIO
      WRITE (2,001) NMV
  001 FORMAT(//'MODOS DE VIBRAÇÃO:'3X,I3)
      IF (NMV.EQ.0) STOP

* ESCREVE AS FREQÊNCIAS NATURAIS E OS MODOS DE VIBRAÇÃO ASSOCIADOS
      DO I=1,NMV
	  MA=0.
	  WRITE(2,*)
	  WRITE(2,*)'++++++++++++++++++++++++++++++++++++++++++++++'
	  WRITE(2,*)
	  WRITE(2,003) I,EIGN(I)**0.5
  003   FORMAT(' A ',I3,' FREQUENCIA NATURAL É DE ',F10.2,' RAD POR S
     &EGUNDO'/)
	  WRITE(2,004) I,(EIGN(I)**0.5)/(2*3.14159)
  004   FORMAT(' A ',I3,' FREQUENCIA NATURAL É DE ',F10.2,' CIC POR S
     &EGUNDO'/)
	  WRITE(2,005) I,(2*3.14159/EIGN(I)**0.5)
  005   FORMAT(' O ',I3,' PERÍODO NATURAL É DE ',F10.2,' SEGUNDOS'/)
	  WRITE(2,006) I 
  006   FORMAT(' O MODO ASSOCIADO A ',I3,' FREQUENCIA NATURAL:'/)

* RETIRA A PARCELA DA ROTACAO
          DO J = 1,NGL
	    MA(J,I)=ABS(VEC(J,I))
	    END DO

* ZERA AS PARCELAS DE ROTAÇAO
          DO J = 1,NNO
	    MA(3*J,I)=0.
	    END DO          

* CALCULA O MÁXIMO DENTRO DO VETOR
          CONT =MA(1,I)
          DO J = 1,NGL-2
		CONT1=MA(J+1,I)
	      IF(CONT1.GT.CONT) THEN
	        IF(CONT1.EQ.CONT) THEN
              CONT=CONT1
	        ELSE 
	        CONT=CONT
	        END IF
            CONT=CONT1
	      ELSE 
	      CONT=CONT
		  END IF
	    END DO

* NORMALIZA OS MODOS DE VIBRAÇAO
          DO J = 1,NGL
		VEC(J,I)=VEC(J,I)/CONT
	    END DO

* ESCREVE OS MODOS DE VIBRAÇAO
	    WRITE(2,007)
  007     FORMAT(7X,'EM X',14X,'EM Y',12X,'EM TETA',/)
		DO J = 1,NNO
	    WRITE(2,008) VEC(3*J-2,I),VEC(3*J-1,I),VEC(3*J,I)
  008     FORMAT(F15.10,3X,F15.10,3X,F15.10)
	    END DO
        WRITE(2,*)
      END DO
      
* PLOTAR MODELO
	DO I=1,NMV

* ATUALIZA O VETOR DE DESLOCAMENTOS PARA SER UTILIZADO NA ROTINA PLOTAR
        DO J=1,NNO
	    U(3*(J-1)+1)=VEC(3*(J-1)+1,I)/50
	    U(3*(J-1)+2)=VEC(3*(J-1)+2,I)/50
	  END DO

!	  CALL PLOTAR(X1,Y1,NO,NEL,NNO,U,NGL,X,Y)
	END DO

	END
C************************************************************************
*            FORMAÇÃO DAS MATRIZES DE RIGIDEZ DA MOLA LINEAR           *
************************************************************************
* VARIÁVEIS LOCAIS:                                                    *
*  I,J........ CONTADORES                                              *
*  KX,KY,KZ... CMOLAS LINEARES DA DIREÇÃO DE UM ELEMENTO               *
*  SR......... MATRIZ DE RIGIDEZ DO ELEMENTO                           *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE MOLA (SR,KX,KY,KZ)                      
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
 	IMPLICIT NONE
	INTEGER I,J
      REAL*8 SR(6,6),KX,KY,KZ

* MATRIZ [SR]
      SR=0.
      SR(1,1) = KX
      SR(1,4) =-KX
      SR(4,4) = KX
      SR(4,1) =-KX

      SR(2,2) = KY
      SR(2,5) =-KY
      SR(5,5) = KY
      SR(5,2) =-KY

      SR(3,3) = KZ
      SR(3,6) =-KZ
	SR(6,6) = KZ
      SR(6,3) =-KZ

!********************

      END 

	SUBROUTINE NATAF (F0,FM,FLB,XM0,R12,R13,XIN,T,XMPV2,XMPV3)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     MEDIA: CALCULA OS VALORES DA FUNCAO DENSIDADE E DA FUNCAO CUMULATIVA 
C            DA DISTR. DE RICE
C     AUTOR: SAGRILO (10/04/06)
C
C     PARAMETROS:
C
C                F0  - FREQ. CRUZAMENTO ZERO
C                FM  - FREQ. MAXIMOS
C                FLB - FATOR LARGURA DE BANDA
C                XMO - AREA DO ESPECTRO
C                R12 - CORRELACAO ENTRE DOIS PICOS CONSEC.
C                R13 - CORRELACAO ENTRE OS PICOS I E I-2
C                XIN - GUESS VALUE
C                T   - REFERENCE PERIODO
C                XMPV2 - SAIDA P/MARKOV 2
C                XMPV3 - SAIDA P/MARKOV 3
C
C
C----------------------------------------------------------------------
C
      DIMENSION R2(2,2), R3(3,3),U2(2),U3(3)
	PTARGET = 0.367D0
	XN = FM*T
	DXI = XIN/10.D0
	XTOL = 1.D-4
C
	R2(1,1) = 1.D0
	R2(2,2) = 1.D0
	R2(1,2) = R12
	R2(2,1) = R12
C
	R3(1,1) = 1.D0
	R3(2,2) = 1.D0
	R3(3,3) = 1.D0
	R3(1,2) = R12
	R3(2,1) = R12
	R3(3,1) = R13
	R3(1,3) = R13
	R3(2,3) = R12
	R3(3,2) = R12
C
C-----MARKOV DOIS PASSOS
C
      XI = XIN
	XA = XIN*0.75D0
	XB = XIN*1.25D0
	ITER = 0
100   CONTINUE
C 
      ITER = ITER + 1     
      CALL RICE (XI,F0,FM,FLB,XM0,FDP1,FCP1)
	FCP2 = FCP1
	CALL BETAEQUI(FCP2,BETA,ISTAT)
	U2(1) = BETA
	U2(2) = BETA      
      CALL PNORM(2,U2,R2,P2)
	PROBI = (P2**(XN-1.D0)/((FCP1)**(XN-2.D0)))
	IF ((DABS(PROBI-PTARGET)/PROBI).LE.XTOL) GOTO 150
	IF (PROBI.GT.PTARGET) THEN
	   XB = XI 
	ELSE
	   XA = XI 
	ENDIF
	XI = (XB + XA)/2.D0
	IF (ITER.GT.200) THEN
	   WRITE(6,*)'NAO CONVERGIU EM NATAF MARKOV 2'
	   GOTO 150
	ENDIF
      GOTO 100
C
150   CONTINUE
C
      XMPV2 = XI 
C      
      XI = XIN
	XA = XIN*0.75D0
	XB = XIN*1.25D0
	ITER = 0
200   CONTINUE
      ITER = ITER + 1
      CALL RICE (XI,F0,FM,FLB,XM0,FDP1,FCP1)
	CALL BETAEQUI(FCP1,BETA,ISTAT)
	U2(1) = BETA
	U2(2) = BETA 
	U3(1) = BETA
	U3(2) = BETA 
	U3(3) = BETA     
      CALL PNORM(2,U2,R2,P2)
	CALL PNORM(3,U3,R3,P3)
	PROBI = (P3**(XN-3.D0)/((P2)**(XN-3.D0)))
	IF ((DABS(PROBI-PTARGET)/PROBI).LE.XTOL) GOTO 250
	IF (PROBI.GT.PTARGET) THEN
	   XB = XI 
	ELSE
	   XA = XI 
	ENDIF
	XI = (XB + XA)/2.D0
	IF (ITER.GT.200) THEN
	   WRITE(6,*)'NAO CONVERGIU EM NATAF MARKOV 3'
	   GOTO 250
	ENDIF
      GOTO 200
C
250   CONTINUE
      XMPV3 = XI
	RETURN
	END
C **********************************************************************
	SUBROUTINE NEWMARK(NGL,NMV,VEC,X1,Y1,NO,NEL,NNO,X2,Y2,DT,
     &                   PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VFMOD,
     &                   VEL,XKM,AREA,ACEL,NSTEP,SG1,NNV,NV,IV,
     &                   X,Y,E,A,IZ,TE,G,FP,QX,QY,NELT,NELP,MG1
     &                   ,GLN,FNAT,FNOD,VCOR,WIND,ITW,AREAW,NS)
C **********************************************************************
C     USE MSFLIB - removed for gfortran portability
	IMPLICIT NONE
	INTEGER AA,AGF,DIAM,GLN,I,INT,INTT,IT,J,K,N,NEL,NELT,NELP,NGL
	INTEGER NMV,NNO,NNV,NO,NSTEP,P,STAT,ITW,NS
	REAL(8) PROF,AMP,FNAT(2),AREA,BETA,CS,GAMMA,DT,T,TTMAX,XKD,XKM,TMAX
	REAL(8) DELTAT,DELTATO,AREAW,ELE,VCOR,ALFAK,ALFAM
	REAL(8) b1,b2,b3,b4,b5,b6

	INTEGER IV(NNO,3),G(NEL,6),NV(NNO),TE(NEL)
	REAL(8) A(NEL),ACEL(NSTEP,2*FLOOR(PROF)),E(NEL),FP(NEL)
      REAL(8) IZ(NEL),MG1(NGL,NGL),QX(NEL),QY(NEL),SG1(NGL,NGL)
	REAL(8) VEC(NGL,NGL),VEL(NSTEP,2*FLOOR(PROF)),VFMOD(NMV)
	REAL(8) X(NNO),X1(NNO),X2(NNO),Y(NNO),Y1(NNO),Y2(NNO)
	REAL(8) FNOD(NGL),WIND(NSTEP),ELEV(NSTEP),CG1(NGL,NGL)


	REAL*8,ALLOCATABLE::AANEW(:,:),VSTO(:),ASTO(:)
	REAL*8,ALLOCATABLE::ANEW(:,:),AST(:,:),VST(:,:)
	REAL*8,ALLOCATABLE::bNEW(:),DESL(:,:),DESLO(:),FF(:)
	REAL*8,ALLOCATABLE::DESLOS(:)

* APONTADOR
	P(I,J)=3*(I-1)+J

      CHARACTER*1 AGFSN
	CHARACTER   SN

	ALLOCATE(AANEW(NGL,NGL),VSTO(NGL),ASTO(NGL))
	ALLOCATE(ANEW(NGL,NGL),AST(NGL,2),VST(NGL,2))
	ALLOCATE(bNEW(NGL),DESL(NGL,2),DESLO(NGL),FF(NGL))
	ALLOCATE(DESLOS(NGL))

C **********************************************************************

* LEITURA DA TAXA DE AMORTECIMENTO
	READ(1,*) CS

* LEITURA DO TEMPO MÁXIMO DE ANÁLISE
	READ(1,*) TMAX

* LEITURA DO INTERVALO DE INTEGRAÇÃO
	READ(1,*) DELTATO
	DELTAT=DELTATO

* LEITURA DA OPÇÃO DE PLOT
	READ (1,*) SN

* LEITURA DO FATOR DE ESCALA PARA VISUALIZAÇÃO
	READ(1,*) AMP

* DADOS INICIAIS DO PROBLEMA

* LEITURA DO INTERVALO DE INTEGRAÇÃO
  150	DELTAT=DELTAT/2.D0


*-----------------------------------
*   PARÂMETROS DE NEWMARK
	GAMMA = 0.5
	BETA  = 0.25
*-----------------------------------

*   PARÂMETROS DE ANÁLISE
      T   =0.D0
      INT =0
      INTT=1
	ANEW=0.D0;AANEW=0.D0
	FF  =0.D0
	DESL=0.D0;DESLO=0.D0
	VST =0.D0
	AST =0.D0
	bNEW=0.D0
	VSTO=0.D0
	ASTO=0.D0
	CG1= 0.D0
	b1=0.D0;b2=0.D0;b3=0.D0;b4=0.D0;b5=0.D0;b6=0.D0
	

C-------- GERA A MATRIZ DE AMORTECIMENTO DE RAYLEIGH
	  DO I=1,2
	  FNAT(I)=FNAT(I)/(2*3.14159)
	  ENDDO
C-- guard: repeated eigenvalues -> use limit 2*CS/(FNAT1+FNAT2)
	  IF (DABS(FNAT(1)-FNAT(2)).GT.1.D-8) THEN
	  ALFAK=2*CS*(FNAT(1)-FNAT(2))/((FNAT(1)**2)-(FNAT(2)**2))
	  ELSE
	  ALFAK=2*CS/(FNAT(1)+FNAT(2))
	  ENDIF
	  ALFAM=2*CS*(FNAT(1))-ALFAK*FNAT(1)**2
	  b1=1/(BETA*DELTAT*DELTAT);b2=1/(BETA*DELTAT);b3=(1/(2*BETA))-1
	  b4=GAMMA/(BETA*DELTAT);b5=1-(GAMMA/BETA)
	  b6=DELTAT*(1-GAMMA/(2*BETA))
	  DO I=1,NGL
	    DO J=1,NGL
	     CG1(I,J)= ALFAK*SG1(I,J)+ ALFAM*MG1(I,J)
	    ENDDO
	  ENDDO

C-------- ^A.d(n+1)=^b GERA A MATRIZ ^A
	  DO I=1,NGL
	    DO J=1,NGL
	     AANEW(I,J)=MG1(I,J)*b1 + CG1(I,J)*b4 + SG1(I,J)
c	     AANEW(I,J)=MG1(I,J)/(BETA*DELTAT*DELTAT) + CG1(I,J)*GAMMA/(BE
c     &                TA*DELTAT) + SG1(I,J)
	    ENDDO
	  ENDDO

	OPEN(3,FILE='DESLOCAMENTO.SAI',STATUS='UNKNOWN')

	WRITE(3,*) '*****************************************'
	WRITE(3,*) '******** DESLOCAMENTOS POR TEMPO ********'
	WRITE(3,*) '*****************************************'

	OPEN(9,FILE='ESFORCOS_INTERNOS.SAI',STATUS='UNKNOWN')

* CABECALHO DO ARQUIVO DE ESFORCOS      
	WRITE (9,*) ' *****************************************'
	WRITE (9,*) ' ********** ESFORCOS POR TEMPO ***********'
 	WRITE (9,*) ' *****************************************'

* PROCESSO DE INTEGRAÇÃO
	DO WHILE (T.LT.TMAX-0.001)
	  T=T+DELTAT
	
* SAI DO PROGRAMA CASO NÃO HAJA CONVERGENCIA
	IF (DELTAT.LT.DELTATO/100) THEN
	DO I=1,NSTEP
	  WRITE(3,*)'X'
	  WRITE(3,101) I*DT
	  WRITE(3,001)
	  DO J=1,NNO
	  WRITE(3,003) J,1E5*SIN(I*DT-I),1E5*SIN(I*DT-I),1E5*SIN(I*DT-I)
	  END DO
	ENDDO
	WRITE(3,*) ' OK'
	CLOSE(3)
	CLOSE(9)
	RETURN
  003 FORMAT(I4,3(G15.2,3X))
	ENDIF

C-------CHAMA E ATUALIZA O VETOR DE FORCAS ON-TIME
	  IF (T.GT.INT*DT) THEN
	  INT=INT+1
	  DO I=1,NGL
	  VSTO(I)=-VST(I,2)
	  ASTO(I)=-AST(I,2)	  
	  ENDDO

c----------------------------------
        CALL FORCA(PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VEL,XKM,AREA,FF,
     *             ACEL,VSTO,ASTO,INT,VEC,VFMOD,NNO,NMV,NGL,DT,NSTEP
     *             ,FNOD,VCOR,WIND,ITW,AREAW,Y1)
	  ENDIF
	  VSTO=0.D0
	  ASTO=0.D0

  	  IF (SN.EQ.'N') THEN 
      STAT = 0
	    WRITE(*,*) 'PROCESSING SIMULATION #',NS
		WRITE(*,101) T
  102     FORMAT('TIME = ',F10.3,' SEC')
	  ENDIF

	  IF (SN.EQ.'S') THEN 
	    WRITE(*,*) 'PROCESSING SIMULATION #',NS
		WRITE(*,101) T
  101     FORMAT('TIME = ',F10.3,' SEC')
	  ENDIF

C-------- ATUALIZA OS VETORES DE VELOCIDADE E ACELERACAO
	  DO I=1,NGL
	  DESL(I,1)=DESL(I,2)
	  DESL(I,2)=0.D0
	  VST(I,1)=VST(I,2)
	  AST(I,1)=AST(I,2)
	  ENDDO

	  bNEW=0.D0
C-------- ^A.d(n+1)=^b GERA O VETOR ^b
	  DO I=1,NGL
	    DO J=1,NGL
            bNEW(I)= bNEW(I) + MG1(I,J)*( DESL(J,1)*b1 + VST(J,1)*b2
     &	  + AST(J,1)*b3 ) +  CG1(I,J)*( DESL(J,1)*b4 - VST(J,1)*b5
     &      - AST(J,1)*b6 )
c            bNEW(I)= bNEW(I) + MG1(I,J)*( DESL(J,1)/(BETA*DELTAT*DELTAT)
c     &	  + VST(J ,1)/(BETA*DELTAT) + AST(J,1)*((1/(2*BETA))-1) )+CG1(
c     &      I,J)*( DESL(J,1)*GAMMA/(BETA*DELTAT) - VST(J,1)*(1-(GAMMA/BE
c     &      TA)) - AST(J,1)*DELTAT*(1-GAMMA/(2*BETA)) )
	    ENDDO
	    bNEW(I)= FF(I)+bNEW(I)
	  ENDDO
	  ANEW=0.D0


C-------- MATRIZ E IMPOSICAO DE VINCULOS
	  DO I=1,NGL
	    DO J=1,NGL
	      ANEW(I,J)= AANEW(I,J)
	    ENDDO
	  ENDDO

	  DO I=1,NNO
        DO J=1,3
        IF (IV(I,J).EQ.1) THEN
          DO 20 K=1,NGL
        	  ANEW(K,P(I,J))=0.
   20       ANEW(P(I,J),K)=0.
            ANEW(P(I,J),P(I,J))=1
            bNEW(P(I,J))=0.
        ENDIF
        ENDDO
	  ENDDO

* OBTEM O VETOR DE DESLOCAMENTOS E ZERA VETORES DE VEL E ACEL    
	  CALL GAUSS (ANEW,DESLO,bNEW,NGL,NNO,NEL,GLN,X1,Y1,1)
	  DO I=1,NGL
	  DESL(I,2)=DESLO(I)
	  VST(I,2)= 0.D0
	  AST(I,2)= 0.D0
	  ENDDO
	  ANEW=0.D0


C-----INTERATIVO DE DIMINUICAO DELTAT SE DIVERGIR	
	IF (ABS(DESL(NGL,2)).GT.100.OR.ABS(DESL(1,2)).GT.100) THEN
	CLOSE(3)
	CLOSE(9)
	GOTO 150
	ENDIF
	
* OBTEM O VETOR DE VELOCIDADES
	  DO I=1,NGL
     		VST(I,2)= (DESL(I,2)-DESL(I,1))*b4 + VST(I,1)*b5 + AST(I,1)*b6
c     		VST(I,2)= (DESL(I,2)-DESL(I,1))*GAMMA/(BETA*DELTAT) + VST(I,1)
c     &	*(1-(GAMMA/BETA)) + AST(I,1)*DELTAT*(1-GAMMA/(2*BETA))
	  END DO

* OBTEM O VETOR DE ACELERACOES
	  DO I=1,NGL
		AST(I,2)= (DESL(I,2)-DESL(I,1))*b1 - VST(I,1)*b2 - AST(I,1)*b3
c		AST(I,2)= (DESL(I,2)-DESL(I,1))/(BETA*DELTAT*DELTAT) - VST(I,1
c     &	)/(BETA*DELTAT) - AST(I,1)*((1/(2*BETA))-1)
	  END DO

* ESCREVE OS DESLOCAMENTOS DE TODOS OS NÓS COM O TEMPO
        IF (T.GT.INTT*DT-DELTAT) THEN
	  IF (T.LT.INTT*DT+DELTAT) THEN
	  INTT=INTT+1
	  WRITE(3,*)'X'
	  WRITE(3,101) T
	  WRITE(3,001)
  001     FORMAT(3X,'NO',7X,'EM X',14X,'EM Y',12X,'EM TETA')
	  DO J=1,NNO
	  WRITE(3,002) J,DESL(3*J-2,2),DESL(3*J-1,2),DESL(3*J,2)
	  END DO
  002     FORMAT(I4,3(F15.10,3X))

* ESCREVE AS REAÇÕES DE APOIO COM O TEMPO
	CALL ESFORCOS (X1,Y1,E,A,IZ,DESLO,NO,NV,TE,IV,NNV,NEL,NGL,G,
     &               NNO,FP,QX,QY,NELT,NELP,T,SG1)
	  ENDIF
	  ENDIF

* ATUALIZA O VETOR DE DESLOCAMENTOS PARA SER UTILIZADO NA ROTINA PLOTAR
	  AA=0.
	  DO WHILE (AA<1E7)
	  AA=AA+1
	  END DO
        DO J=1,NNO
	    X2(J)=DESL(3*(J-1)+1,2)*AMP
	    Y2(J)=DESL(3*(J-1)+2,2)*AMP
	  END DO

	  IF (SN.EQ.'S') THEN 
	    ELE=ELEV(INTT) 
	    CALL PLOTAR(X1,Y1,NO,NEL,NNO,DESL,NGL,X2,Y2,PROF,ELE)
	  ENDIF

	END DO

	DEALLOCATE(AANEW,VSTO,ASTO,ANEW,AST,VST,bNEW,DESL,DESLO,FF,DESLOS)

	WRITE(3,*) ' OK'
	CLOSE(3)
	WRITE(9,*) '    OK'
	CLOSE(9)

	END
      SUBROUTINE NORIGH (A1,A2,A3,U,X,ITYPE)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     NORIGH - TRANSFORMA UMA VAR. GAUSSIANA NORMA. U PARA UMA UMA VAR.
C              X NORM. USANDO O POL. DE HERMITE E VICE-VERSA
C
C     PARAMETROS : A1,..A3 - COEF. DE HERMITE
C				 U - VALOR VAR. GAUSSIANA
C                  X = VARIAVEL NORMALIZADA ESPACO ORIGINAL
C                  ITYPE : 1 - GAUSSIANA P/ ORIGINAL NOR. 
C                          2 - ORIGINAL NOR. P/GAUSSIANA 
C
C
C     AUTOR : SAGRILO (08/2000)
C
C----------------------------------------------------------------------
C
      TOL = 0.00001D0
	ITER = 0
	NMAX = 200
      IF (ITYPE.EQ.1) THEN
	   X = A1*U + A2*(U*U-1.D0)+A3*(U*U*U-3.D0*U)
      ENDIF
	IF (ITYPE.EQ.2) THEN
	   UI =-20.00D0
	   US = 20.00D0
	   UA = X
100	   FI = A1*UA + A2*(UA*UA-1.D0)+A3*(UA*UA*UA-3.D0*UA) - X
         IF (DABS(FI).LE.TOL) THEN
	      GOTO 30
	   ELSE
	      ITER = ITER + 1
	      IF (FI.LT.0.D0) THEN
		     UI = UA
		  ELSE
		     US = UA
	      ENDIF
		  UA = (US+UI)/2.D0
	   ENDIF
	   IF (ITER.GT.NMAX) THEN
	      WRITE(6,101)
	      RETURN
	   ENDIF
	   GOTO 100
30       U = UA	      	  		  	    
	ENDIF   
101   FORMAT(//,5X,' IT WAS NOT IMPOSSIBLE THE INVERSION IN THE',/,
     *          5X,' HERMITE MODEL')		
C
	RETURN
	END
C************************************************************************
*   LEITURA E IMPRESSÃO DOS DADOS DOS NÓS (COORD., VÍNCULOS E CARGAS)  *
************************************************************************
* VARIÁVEIS LOCAIS:                                                    *
*  I,J,K... CONTADORES                                                 *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE NOS (NNO,NNV,X,Y,FA,IV,NV,GLN,X1,Y1,NNC)
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
      IMPLICIT NONE
      INTEGER I,J,K,GLN,NNO,NNC,NNV,NV(NNO),IV(NNO,GLN)
	REAL*8 X(NNO),Y(NNO),FA(NNO,GLN),X1(NNO),Y1(NNO)

* LER E IMPRIMIR PONTOS NODAIS
	WRITE(2,*)
	WRITE(2,*) '     ************************************************
     &***************'
	WRITE(2,*) '     *                                               
     &              *'
		WRITE(2,*) '     *     ANÁLISE DINÂMICA DE ESTRUTURAS DE BAR
     &RA NO PLANO      *'
	WRITE(2,*) '     *                                               
     &              *'
	WRITE(2,*) '     ************************************************
     &***************'

	WRITE (2,80)
   80 FORMAT('PONTOS NODAIS:'//5X'NÓ'8X'X'14X'Y'/)
      DO I=1,NNO
        READ  (1,* ) J,X(J),Y(J)
	  X1(J)=X(J)
	  Y1(J)=Y(J)
        WRITE (2,15) J,X(J),Y(J)
   15   FORMAT(2X, I5, 2(G15.5))
      END DO

* LER E IMPRIMIR NÓS VINCULADOS
      WRITE (2,50)
   50 FORMAT(//'VÍNCULOS:'//5X,'NÓ'7X'DESL.X'4X'DESL.Y'4X'ROT.Z'/)
      READ (1,*) NNV
	NV=0.D0;IV=0.D0
	DO I=1,NNV
        READ  (1,* ) NV(I),(IV(NV(I),J),J=1,GLN)
        WRITE (2,60) NV(I),(IV(NV(I),J),J=1,GLN)
   60   FORMAT(2X,I5,3(5X,I5))
      END DO

* LER E IMPRIMIR NÓS CARREGADOS
	READ (1,*) NNC
      IF (NNC.NE.0)  WRITE (2,65)
   65 FORMAT(//'FORÇAS NODAIS:'//5X'NÓ'10X'FX'13X'FY'13X'MZ'/)
      FA=0.D0
      DO I=1,NNC
        READ  (1,* ) J,(FA(J,K),K=1,GLN)
        WRITE (2,75) J,(FA(J,K),K=1,GLN)
   75   FORMAT(2X,I5,3(F15.5))

	END DO
	END
	SUBROUTINE OPTIMIZE (NPEAK,P,CDF,XKOT)

	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     AUTOR: SAGRILO 25/04
C
C     PARAMETROS:
C
C                N  - No. DE PONTOS
C                V  - VETOR COM OS N PONTOS
C
C----------------------------------------------------------------------
	DIMENSION P(NPEAK), CDF(NPEAK)	
C
      NITER = 10001
	TOL = 10D-5
      XK1 = 0.D0
	XK2 = 99.D0
	ERRO = 9999.D0
	DX = (XK2-XK1)/(DFLOAT(NITER-1))
	DO I = 1, NITER
	   XK = XK1 + DFLOAT(I-1)*DX
	   CALL ERRODIS (NPEAK,P, CDF, XK, ERROI)
	   IF (ERROI.LT.ERRO) THEN
	      ERRO = ERROI
		  XKOT = XK
	   ENDIF 
	ENDDO
C
	RETURN
	END
	SUBROUTINE ERRODIS (NPEAK,P, CDF, XK, ERRO)
	IMPLICIT REAL*8 (A-H,O-Z)
	DIMENSION P(NPEAK), CDF(NPEAK)
	XLIM = 1.D0/(2.D0*XK)
	ERRO = 0.D0
	DO I = 1, NPEAK
	   PI = P(I)
	   IF (PI.LE.XLIM) THEN
	      FXI = 1.D0 - DEXP(-0.5D0*PI*PI)
	   ELSE
	      ARG = (1.D0/(2.D0*XK))*(PI-(1.D0/(4.D0*XK)))
	      FXI = 1.D0 - DEXP(-ARG)
	   ENDIF
	   ERRO = DABS(FXI-CDF(I)) + ERRO
	ENDDO
	ERRO = ERRO/DFLOAT(NPEAK)
	RETURN
	END
      SUBROUTINE PERFIL (WN,PROF,PERFI)
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
	DOUBLE PRECISION KAP,PERFI(INT(PROF)),Z(INT(PROF))
C-----------------------------------------------------------------------
C     CALCULA O PERFIL DE VELOCIDADES E ACELERAÇÕES COM PROFUNDIDADE
C--------------------------------------------------------------------

C	DEFINICAO DO VALOR DA GRAVIDADE
	G = 9.81
	
C	DEFINICAO DA TOLERANCIA
	TOL=0.001

C	RESOLUCAO DA EQUACAO DA DISPERSAO PARA AS DIFERENTES FREQUENCIAS

	KAP=0.0001
	DO WHILE (DABS((WN**2)-G*KAP*TANH(KAP*PROF)).GE.TOL)
	KAP=KAP+0.0001
	END DO

C	GERAÇÃO DO PERFIL PELA PROFUNDIDADE

	DO J = 1,FLOOR(PROF)
		Z(J) = 1-J
		PERFI(J) = COSH(KAP*(PROF+Z(J))) / SINH(KAP*PROF)
	ENDDO
      
	RETURN
      END
      SUBROUTINE PIERSON ( HS, TZ, W, SP )
C**********************************************************************
C*                                                                    *
C*    FUNCTION  : PIERSON                                             *
C*                                                                    *
C*    OBJETIVO :  FORNECE A ORDENADA NO ESPECTRO DE PIERSON           *
C*                MOSCOWITZ PARA UMA DETERMINADA FREQUENCIA           *
C*                                                                    *
C*                                                                    *
C*                                                                    *
C*    CODIFICADO POR :   MARCOS QUEIJA DE SIQUEIRA                    *
C*                       LUIS VOLNEI SAGRILO                          *
C*                                                                    *
C*                                                                    *
C*                                                                    *
C**********************************************************************
C                                                                     -
C   PARAMETROS :                                                      -
C                                                                     -
C                                                                     -
C----------------------------------------------------------------------
C
      IMPLICIT REAL*8 (A-H,O-Z)
C
C
	PI = DACOS(-1.0D0)
      B = (( (2.0D0*PI)/TZ )**4.0D0)/ PI
      A = ( B*(HS**2.0D0) ) / 4.0D0
C
      AUX1 = A / (W**5)
      AUX2 = -B / (W**4)
      IF (AUX2.GT.-30) THEN
        SP = AUX1 * (DEXP(AUX2))
      ELSE
        SP = 0.0D0
      ENDIF
C
      RETURN
      END
************************************************************************
*                       PLOTAGEM DA ESTRUTURA                          *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE PLOTAR (X,Y,NO,NEL,NNO,U,NGL,X1,Y1,PROF,ELE)
C     Portable headless replacement for Intel/Microsoft QuickWin plotting.
C     Numerical execution and output files are preserved; no GUI is opened.
      IMPLICIT NONE
      INTEGER NEL,NNO,NGL,NO(2,NEL)
      REAL*8 X(NNO),Y(NNO),U(NGL),X1(NNO),Y1(NNO),PROF,ELE
      RETURN
      END
      SUBROUTINE PNORM (N, Y, R, CDFN)
C-----------------------------------------------------------------
C
C      dnorm : rotina para calculo da probabilidade cumulativa
C              para a distribuicao normal padrao corr. ate 3-D
C
C      autor : luis sagrillo (10/04/06)
C
C      entrada :
C                n - dimensao do problema
C                y - ponto de interesse
C                r - matriz de correlacao
C
C      saida   :
C                cdfn - probabilidade acumulada 
C
C-----------------------------------------------------------------
C     USE MSIMSL - removed for gfortran portability
      IMPLICIT REAL*8(A-H,O-Z)
	DIMENSION R(N,N), Y(N), XN(12), W(12), VAU(3)
C
      PI = DACOS(-1.0D0)
c
c--12 gauss points e weights for numerical integration
c
      XN(1)=.125233408511469
      XN(2)=-XN(1)
      XN(3)=.367831498998180
      XN(4)=-XN(3)
      XN(5)=.587317954286617
      XN(6)=-XN(5)
      XN(7)=.769902674194305
      XN(8)=-XN(7)
      XN(9)=.904117256370475
      XN(10)=-XN(9)
      XN(11)=.981560634246719
      XN(12)=-XN(11)
      W(1)=.249147045813403
      W(2)=W(1)
      W(3)=.233492536538355
      W(4)=W(3)
      W(5)=.203167426723066
      W(6)=W(5)
      W(7)=.160078328543346
      W(8)=W(7)
      W(9)=.106939325995318
      W(10)=W(9)
      W(11)=.047175336386512
      W(12)=W(11)
c
C 
      IF (N.EQ.1) THEN 
	   YY = Y(1)   
         XV = YY/DSQRT(2.0D0)
         YA  = DERF(XV)
         PROB = 0.5D0 + 0.5D0*YA
         CDFN = PROB
	ENDIF
C
      IF (N.EQ.2) THEN
	   RO = R(1,2)
	   YY = Y(1)
	   ZZ = Y(2)
         XV = YY/DSQRT(2.0D0)
         YA  = DERF(XV)
         P1 = 0.5D0 + 0.5D0*YA
         XV = ZZ/DSQRT(2.0D0)
         YA  = DERF(XV)
         P2 = 0.5D0 + 0.5D0*YA
C
         VINT = 0.0D0
         A =  RO/2.0
         B = -RO/2.0
         DO IK = 1,12
            XI = A + B*XN(IK)
            FUNC = (1.D0/(DSQRT(1.0-XI*XI)))*
     *              DEXP(-(YY*YY+ZZ*ZZ-2*XI*ZZ*YY)/
     *             (2.D0*(1.D0-XI*XI)))
            VINT = VINT + FUNC*W(IK)
         ENDDO
         VINT = A*VINT/(2.D0*PI)
	   CDFN = P1*P2 + VINT
C
         VINT = 0.D0
         NINT = 400
	   XINF = -8.0D0
	   DX = (Y(1) - XINF)/DFLOAT(NINT)
	   DY = (Y(2) - XINF)/DFLOAT(NINT)
	   DO I = 1, NINT
	      VAU(1) = XINF + DX*DFLOAT(I-1) + DX/2.D0
	      DO J = 1, NINT
	         VAU(2) = XINF + DY*DFLOAT(J-1) + DY/2.D0
	         CALL DNORM(2, VAU, R, PDFN)
	         VINT = VINT + PDFN
	      ENDDO
	   ENDDO
	   CDFN = VINT*DX*DY
	ENDIF
C
      IF (N.EQ.3) THEN
	   NINT = 200
	   XINF = -8.0D0
	   DX = (Y(1) - XINF)/DFLOAT(NINT)
	   DY = (Y(2) - XINF)/DFLOAT(NINT)
	   DZ = (Y(3) - XINF)/DFLOAT(NINT)
	   VINT = 0.D0
	   DO I = 1, NINT
	      VAU(1) = XINF + DX*DFLOAT(I-1) + DX/2.D0
	      DO J = 1, NINT
	         VAU(2) = XINF + DY*DFLOAT(J-1) + DY/2.D0
	         DO K = 1, NINT
	            VAU(3) = XINF + DZ*DFLOAT(K-1) + DZ/2.D0
	            CALL DNORM(3, VAU, R, PDFN)
	            VINT = VINT + PDFN
	         ENDDO
	      ENDDO
	   ENDDO
	   CDFN = VINT*DX*DY*DZ
	ENDIF		 
C
      RETURN
      END
************************************************************************
* FORMAÇÃO DAS MATRIZES DE RIGIDEZ E DE ROTAÇÃO DO ELEM. PORTICO PLANO *
************************************************************************
* VARIÁVEIS LOCAIS:                                                    *
*  I,J,K... CONTADORES                                                 *
*  N....... NÚMERO DO N-ÉSIMO ELEMENTO CONSIDERADO                     *
*  R....... MATRIZ DE ROTAÇÃO DO ELEMENTO                              *
*  SR...... MATRIZ DO ELEMENTO RESULTANTE DO PRODUTO [S].[R]           *
*  L....... COMPRIMENTO DE UM ELEMENTO                                 *
*  CX,CY... COSSENOS DIRETORES DA DIREÇÃO DE UM ELEMENTO               *
*  DX,DY... PROJEÇÕES DE UM ELEMENTO NAS DIREÇÕES X E Y                *
*  S....... MATRIZ DE RIGIDEZ DO ELEMENTO                              *
*  ME...... MASSA ESPECIFICA DO ELEMENTO                               *
*  M....... MATRIZ DE MASSA DO ELEMENTO                                *
*  MR...... MATRIZ DO ELEMENTO RESULTANTE DO PRODUTO [M].[R]           *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE PORT2D (SR,R,X,Y,E,A,IZ,NO,N,L,CX,CY,NNO,NEL,ME,MR)                      
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
      IMPLICIT NONE
	INTEGER NEL,NO(2,NEL),N,I,J,K,NNO
      REAL*8 X(NNO),Y(NNO),E,A,IZ,S(6,6),R(6,6),SR(6,6),L,CX,CY,DX,DY
	REAL*8 M(6,6),ME,MR(6,6)

* PROJEÇÕES (DX,DY), COMPRIMENTO (L) E COSSENOS DIRETORES (CX,CY)
      DX=X(NO(2,N))-X(NO(1,N))
      DY=Y(NO(2,N))-Y(NO(1,N))
      L=SQRT(DX**2+DY**2)
      CX=DX/L
      CY=DY/L

* MATRIZ DE ROTAÇÃO [R]
      R=0.
      R(1,1) = CX
      R(1,2) = CY
      R(2,1) =-CY
      R(2,2) = CX
      R(3,3) = 1
      R(4,4) = CX
      R(4,5) = CY
      R(5,4) =-CY
      R(5,5) = CX
      R(6,6) = 1
* PARTE TRIANGULAR SUPERIOR DE [S]
      S=0.
      S(1,1) = E*A/L
      S(1,4) =-E*A/L
      S(2,2) = 12*E*IZ/L**3
      S(2,3) =  6*E*IZ/L**2
      S(2,5) =-12*E*IZ/L**3
      S(2,6) =  6*E*IZ/L**2
      S(3,3) =  4*E*IZ/L
      S(3,5) = -6*E*IZ/L**2
      S(3,6) =  2*E*IZ/L
      S(4,4) = E*A/L
      S(5,5) = 12*E*IZ/L**3
      S(5,6) = -6*E*IZ/L**2
      S(6,6) =  4*E*IZ/L

* PARTE TRIANGULAR INFERIOR DE [S]
      DO 10 I=2,6
      DO 10 J=1,(I-1)
   10 S(I,J)=S(J,I)

* PRODUTO [S].[R]
      SR=0.
      DO 15 I=1,6
      DO 15 J=1,6
      DO 15 K=1,6
   15 SR(I,J) = SR(I,J) + S(I,K)*R(K,J)


* MATRIZ DE MASSA DO ELEMENTO DE PÓRTICO - PARTE SUPERIOR DE [M]
      M=0.
	M(1,1)=((ME*A)*L/420)*(140)
	M(1,4)=((ME*A)*L/420)*(70)
	M(2,2)=((ME*A)*L/420)*(156)
	M(2,3)=((ME*A)*L/420)*(22*L)
	M(2,5)=((ME*A)*L/420)*(54)
	M(2,6)=((ME*A)*L/420)*(-13*L)
	M(3,3)=((ME*A)*L/420)*(4*L**2)
	M(3,5)=((ME*A)*L/420)*(13*L)
	M(3,6)=((ME*A)*L/420)*(-3*L**2)
	M(4,4)=((ME*A)*L/420)*(140)
	M(5,5)=((ME*A)*L/420)*(156)
	M(5,6)=((ME*A)*L/420)*(-22*L)
	M(6,6)=((ME*A)*L/420)*(4*L**2)

* PARTE TRIANGULAR INFERIOR DE [M]
      DO 12 I=2,6
      DO 12 J=1,(I-1)
   12 M(I,J)=M(J,I)

* PRODUTO [M].[R]
      MR=0.
      DO 20 I=1,6
      DO 20 J=1,6
      DO 20 K=1,6
   20 MR(I,J) = MR(I,J) + M(I,K)*R(K,J)

      END 

************************************************************************
*             PREPARAÇÃO DO ARQUIVO DE DADOS "ANEST.DAT"               *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE PREPARQ 
*-----------------------------------------------------------------------
      IMPLICIT NONE
      CHARACTER LINHA*80,ARQ*20,ARQEXT*20
      INTEGER IOS

* ABRIR ARQUIVO DE DADOS
      WRITE (*,*) 'ARQUIVO DE DADOS ? '
      READ (*,'(A20)') ARQ
      OPEN(4,FILE=ARQ)
      OPEN(1,FILE='ANEST.DAT')

* ABRIR ARQUIVO DE SAÍDA COM EXTENSÃO .SAI

      ARQEXT=ARQ(1:(INDEX(ARQ,' ')-1))//'.SAI'
      OPEN(UNIT=2,FILE=ARQEXT)

* ABRIR ARQUIVO 'SCRATCH' PARA GRAVAR [SG] E {F}
      OPEN (3,STATUS='SCRATCH',FORM='UNFORMATTED')

* PREPARAR ARQUIVO DE DADOS (ANEST.DAT)
      DO
	 READ (4,'(A80)',IOSTAT=IOS) LINHA
	 IF (IOS.NE.0) EXIT
	 IF ((LINHA(:1)).NE.";") WRITE (1,'(A80)') LINHA
      END DO
	REWIND(1)

* LER E IMPRIMIR TITULO
      READ (1,*) LINHA
	WRITE (2,*) LINHA
      END
	SUBROUTINE RETORNA ()
     
	RETURN
	
	END SUBROUTINE RETORNA
      SUBROUTINE RICE (X,F0,FM,FLB,XM0,FDP,FCP)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     MEDIA: CALCULA OS VALORES DA FUNCAO DENSIDADE E DA FUNCAO CUMULATIVA 
C            DA DISTR. DE RICE
C     AUTOR: SAGRILO (10/04/06)
C
C     PARAMETROS:
C
C                X   - PONTO DE INTERESSE
C                F0  - FREQ. CRUZAMENTO ZERO
C                FM  - FREQ. MAXIMOS
C                FLB - FATOR LARGURA DE BANDA
C                XMO - AREA DO ESPECTRO
C                FDP - FUNCAO DENSIDADE DE PROB.
C                FCP - FUNCAO CUMALATIVA DE PROB.
C
C----------------------------------------------------------------------
C
      R = 1.D0
      ALFA = F0/FM
      EP = X/DSQRT(XM0)
C
      AUX1 = EP/(DSQRT(1.D0-ALFA*ALFA))
      CALL DNORM(1,AUX1,R, PDFN)
	AUX2 = AUX1*ALFA
	CALL PNORM(1,AUX2,R, CDFN)
	FDP = DSQRT(1.D0-ALFA*ALFA)*PDFN+ALFA*EP*CDFN*DEXP(-EP*EP/2.D0)
	FDP = FDP/DSQRT(XM0)
C
      CALL PNORM(1,AUX1,R, CDFN2)
	FCP = CDFN2 - ALFA*DEXP(-EP*EP/2.D0)*CDFN	 
C
	RETURN
	END
C **********************************************************************
	SUBROUTINE RUNGE (NGL,NMV,VMMOD,VKMOD,VFMOD,VEC,X1,Y1,NO,NEL,NNO,
     &                  X2,Y2,DT,PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VEL,
     &                  XKM,AREA,ACEL,NSTEP,SG1,NNV,NV,IV,X,Y,E,
     &                  A,IZ,TE,G,FP,QX,QY,NELT,NELP,FNOD,VCOR,WIND,ITW,
     &                  AREAW,NS,DESLR)
C **********************************************************************
C     USE MSFLIB - removed for gfortran portability
	IMPLICIT NONE
      INTEGER STAT,NS
	INTEGER I,J,K,N,NGL,RK,NMV,AUX,RUNGEK,INT,INTT
	INTEGER NNO,NO,NEL,AA,NNV,NV(NNO),IV(NNO,3),ITW
	INTEGER NSTEP
	REAL(8) T,TMAX,DELTAT,VMMOD(NMV),VKMOD(NMV),VFMOD(NMV),FF(NGL)
	REAL(8) V(2*NMV),FRK(2*NMV),TA(NSTEP),DESL(NGL),VEC(NGL,NGL)
	REAL(8) X1(NNO),Y1(NNO),X2(NNO),Y2(NNO),SG1(NGL,NGL)
	REAL(8) VST(NGL),AST(NGL),RA(NGL),DELTATO,AMP,FNOD(NGL)
	DOUBLE PRECISION F,H,CS,VCOR
	REAL(8) ALFA,OMEGA,AREAW,DESLO(NGL),DESLR(NGL)
	CHARACTER SN

C-----------------------------------
	REAL*8 DT
      REAL*8 PROF
      CHARACTER*1 AGFSN
      REAL*8 AGF
      INTEGER IT
      REAL*8 XKD
      REAL*8 DIAM
      REAL*8 ELEV(NSTEP)
      REAL*8 VEL(NSTEP,2*FLOOR(PROF))
      REAL*8 XKM
      REAL*8 AREA
      REAL*8 ACEL(NSTEP,2*FLOOR(PROF))
	REAL*8 WIND(NSTEP),ELE

C-----------------------------------
      INTEGER NELT,NELP,G(NEL,6),TE(NEL)
	REAL*8 X(NNO),Y(NNO),E(NEL),A(NEL),IZ(NEL),FP(NEL),QX(NEL),QY(NEL)


* LEITURA DA TAXA DE AMORTECIMENTO
	READ(1,*) CS

* LEITURA DO TEMPO MÁXIMO DE ANÁLISE
	READ(1,*) TMAX

* LEITURA DO INTERVALO DE INTEGRAÇÃO
	READ(1,*) DELTATO
	DELTAT=DELTATO

* LEITURA DA OPÇÃO DE PLOT
	READ (1,*) SN

* LEITURA DO FATOR DE ESCALA PARA VISUALIZAÇÃO
	READ(1,*) AMP

* NÚMERO DE EQUAÇÕES DESACOPLADAS
      N = 2*NMV

* DADOS INICIAIS DO PROBLEMA

* LEITURA DO INTERVALO DE INTEGRAÇÃO
  150	DELTAT=DELTAT/2

C-----------------------------------
	VFMOD=0.D0
	FRK=0.0D00
	VST=0.D0
	AST=0.D0
C-----------------------------------

*   PARÂMETRO RUNGE
	RK=1.
	DESL=0.0D00

*   VELOCIDADE E ACELERAÇÃO INICIAL
	V = 0.

*   VELOCIDADE E ACELERAÇÃO OBTIDO DA ROTINA RUNGE-KUTTA
      FRK = 0.

*   PARÂMETROS DE TEMPO PARA A ANÁLISE
      T=0.D0
	I=1
      INT=0
      INTT=1

	OPEN(3,FILE='DESLOCAMENTO.SAI',STATUS='UNKNOWN')

	WRITE(3,*) '*****************************************'
	WRITE(3,*) '******** DESLOCAMENTOS POR TEMPO ********'
	WRITE(3,*) '*****************************************'

	OPEN(9,FILE='ESFORCOS_INTERNOS.SAI',STATUS='UNKNOWN')

* CABECALHO DO ARQUIVO DE ESFORCOS      
	WRITE (9,*) ' *****************************************'
	WRITE (9,*) ' ********** ESFORCOS POR TEMPO ***********'
 	WRITE (9,*) ' *****************************************'

* PROCESSO DE INTEGRAÇÃO
	DO WHILE (T.LT.TMAX-0.001)
	  T=T+DELTAT

* SAI DO PROGRAMA CASO NÃO HAJA CONVERGENCIA
	IF (DELTAT.LT.DELTATO/100) THEN
	DO I=1,NSTEP
	  WRITE(3,*)'X'
	  WRITE(3,101) I*DT
	  WRITE(3,001)
	  DO J=1,NNO
	  WRITE(3,003) J,1E5*SIN(I*DT-I),1E5*SIN(I*DT-I),1E5*SIN(I*DT-I)
	  END DO
	ENDDO
	WRITE(3,*) ' OK'
	CLOSE(3)
	CLOSE(9)
	RETURN
  003 FORMAT(I4,3(G15.2,3X))
	ENDIF

C-------CHAMA E ATUALIZA O VETOR DE FORCAS ON-TIME
	  IF (T-DELTAT.GT.INT*DT) THEN
	  VFMOD=0.
	  INT=INT+1

c---------------------------------
	  IF(INT.EQ.1)THEN;VST=0.D0;AST=0.D0;ENDIF
	  FF=0.D0
        CALL FORCA(PROF,AGFSN,AGF,IT,XKD,DIAM,ELEV,VEL,XKM,AREA,FF,
     *             ACEL,VST,AST,INT,VEC,VFMOD,NNO,NMV,NGL,DT,NSTEP,
     *             FNOD,VCOR,WIND,ITW,AREAW,Y1)
	  ENDIF

  	  IF (SN.EQ.'N') THEN 
      STAT = 0
	    WRITE(*,*) 'PROCESSING SIMULATION #',NS
		WRITE(*,101) T
  102     FORMAT('TIME = ',F10.3,' SEC')
	  ENDIF

	  IF (SN.EQ.'S') THEN 
	    WRITE(*,*) 'PROCESSING SIMULATION #',NS
		WRITE(*,101) T
  101     FORMAT('TIME = ',F10.3,' SEC')
	  ENDIF

	  DESL=0.0D00
	  RK=1
	DO WHILE (RK.EQ.1)
	  RK = RUNGEK (N,V,FRK,T,DELTAT)
	  DO J = 1,NMV
	  FRK(J) = V(J+NMV)
	  FRK(J+NMV)=(1/VMMOD(J))*(VFMOD(J)-2*CS*VMMOD(J)*
     &((VKMOD(J)/VMMOD(J))**0.5)*V(J+NMV)-VKMOD(J)*V(J))
	  END DO
	END DO
	
* OBTEM O VETOR DE DESLOCAMENTOS     
	  DO J=1,NGL
	    DO K=1,NMV
	    DESL(J)=DESL(J)+VEC(J,K)*V(K)
	    END DO
	  END DO
	FRK=0.

C-----INTERATIVO DE DIMINUICAO DELTAT SE DIVERGIR	

	IF (ABS(DESL(NGL)).GT.100.OR.ABS(DESL(1)).GT.100) THEN
	CLOSE(3)
	CLOSE(9)
	GOTO 150
	ENDIF
	
* OBTEM O VETOR DE VELOCIDADES
	  DO J=1,NGL
	    DO K=1,NMV
	    VST(J)=VST(J)+VEC(J,K)*V(K+NMV)
	    END DO
	  END DO

* OBTEM O VETOR DE ACELERACOES
	  DO J=1,NGL
	    DO K=1,NMV
	    AST(J)=AST(J)+VEC(J,K)*FRK(K+NMV)
	    END DO
	  END DO

* INCLUI A PARCELA ESTÁTICA
	DO I=1,NGL
	 DESL(I)=DESL(I)+DESLR(I)
	ENDDO

* ESCREVE OS DESLOCAMENTOS DE TODOS OS NÓS COM O TEMPO
        IF (T.GT.INTT*DT-DELTAT) THEN
	  IF (T.LT.INTT*DT+DELTAT) THEN
	  INTT=INTT+1
	  WRITE(3,*)'X'
	  WRITE(3,101) T
	  WRITE(3,001)
  001     FORMAT(3X,'NO',7X,'EM X',14X,'EM Y',12X,'EM TETA')
	  DO J=1,NNO
	  WRITE(3,002) J,DESL(3*J-2),DESL(3*J-1),DESL(3*J)
	  END DO
  002     FORMAT(I4,3(F15.10,3X))

* ESCREVE AS REAÇÕES DE APOIO COM O TEMPO
	CALL ESFORCOS (X1,Y1,E,A,IZ,DESL,NO,NV,TE,IV,NNV,NEL,NGL,G,
     &               NNO,FP,QX,QY,NELT,NELP,T,SG1)
	  ENDIF
	  ENDIF

* ATUALIZA O VETOR DE DESLOCAMENTOS PARA SER UTILIZADO NA ROTINA PLOTAR
	  AA=0.
	  DO WHILE (AA<1E7)
	  AA=AA+1
	  END DO
        DO J=1,NNO
	    X2(J)=DESL(3*(J-1)+1)*AMP
	    Y2(J)=DESL(3*(J-1)+2)*AMP
	  END DO

	  IF (SN.EQ.'S') THEN
	    ELE=ELEV(INTT) 
	    CALL PLOTAR(X1,Y1,NO,NEL,NNO,DESL,NGL,X2,Y2,PROF,ELE)
	  ENDIF

	END DO
	
	WRITE(3,*) ' OK'
	CLOSE(3)
	WRITE(9,*) '    OK'
	CLOSE(9)

	END

* FUNCAO RUNGE-KUTTA

C***************************************************************
C               Método de RUNGE-KUTTA                          *                                                              
C    FUNÇÃO RUNGE:                                             *
C    Precisão de Quarta ordem RK4                              *
C    divisão em 2N equações orinarias de primeira ordem.       *                                                              
C    A derivada y(j) deve ser considerada quatro vezes em      *
C    cada "step" de integração pelo programa principal.        *                                                              
C    A função deve ser chamada cinco vezes em cada "step"      *
C    (pass(1)...pass(5)).                                      *
C    Variáveis empregadasC                                     *
C    M..........contador dos passosC                           *
C    SAVEY(J)...guarda o valor inicila de y(j)                 *
C    PHI(J).....função incremento da da j-ésima equação.       *
C    Obs:C                                                     *                                                            
C    N deve ser no máximo igual a 900,ou seja, o sistema       *
C    original deve ter no máximo 450 equações diferenciais     *
C    ordinárias de segunda ordem.                              *                                                      
C***************************************************************
      FUNCTION RUNGEK(N,Y,F,X,H)

      IMPLICIT DOUBLEPRECISION (A-H,O-Z)
      DOUBLE PRECISION Y,F,X,H
      INTEGER RUNGEK
      DIMENSION PHI(N),SAVEY(N),Y(N),F(N)
      DATA M/0/
C
      M=M+1
      GO TO (1,2,3,4,5) M
C             
C............PASS 1....................................
    1 RUNGEK=1
      RETURN
C
C............PASS 2....................................
    2 DO 22 J=1,N
      SAVEY(J)=Y(J)
      PHI(J)=F(J)
   22 Y(J)=SAVEY(J) + 0.5*H*F(J)
      X=X + 0.5*H
      RUNGEK=1
      RETURN
C
C............PASS 3....................................
    3 DO 33 J=1,N
      PHI(J)=PHI(J) + 2.0*F(J)         
   33 Y(J)=SAVEY(J) + 0.5*H*F(J)
      RUNGEK=1
      RETURN
C
C............PASS 4....................................
    4 DO 44 J=1,N
      PHI(J)=PHI(J) + 2.0*F(J)
   44 Y(J)=SAVEY(J) + H*F(J)
      X=X + 0.5*H
      RUNGEK=1
      RETURN
C
C............PASS 5....................................
    5 DO 55 J=1,N
   55 Y(J)=SAVEY(J) + (PHI(J) + F(J))*H/6.0
      M=0
      RUNGEK=0
      RETURN
      END
C **************************************************************************************************************************************
*            FORMAÇÃO DO SISTEMA DE EQUAÇÕES [SG].{U}={F}              *
************************************************************************
* VARIÁVEIS LOCAIS:                                                    *
*  I,J,K... CONTADORES                                                 *
*  N....... NÚMERO DO N-ÉSIMO ELEMENTO CONSIDERADO                     *
*  P(I,J).. POSIÇÃO (NÚMERO) DO G.L. GLOBAL DO NÓ I DIREÇÃO J (FUNÇÃO) *
*  R....... MATRIZ DE ROTAÇÃO DO ELEMENTO                              *
*  SR...... MATRIZ DO ELEMENTO RESULTANTE DO PRODUTO [S].[R]           *
*  SG...... MATRIZ DE RIGIDEZ GLOBAL DA ESTRUTURA                      *
*  L....... COMPRIMENTO DE UM ELEMENTO                                 *
*  FEQV.... VETOR DE FORÇAS NODAIS EQUIVALENTES                        *
*  MR...... MATRIZ DO ELEMENTO RESULTANTE DO PRODUTO [M].[R]           *
*  MG...... MATRIZ DE MASSA GLOBAL DA ESTRUTURA                        *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE SISTEMA(X,Y,E,A,IZ,SG,F,FA,NO,IV,TE,NGL,NNO,NEL,G,GLN,
     &                   FP,QX,QY,KX,KY,KZ,ESF,ME,MG,SG1,MG1)                         
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
      IMPLICIT NONE
      INTEGER I,J,K,NNO,NGL,GLN,NEL,N,P,IV(NNO,GLN),NO(2,NEL),
     &        G(NEL,6),TE(NEL),II
      REAL*8 X(NNO),Y(NNO),E(NEL),A(NEL),IZ(NEL),FA(NNO,GLN),F(NGL),L,
     &SG(NGL,NGL),R(6,6),SR(6,6),FP(NEL),QX(NEL),QY(NEL),CX,CY,FEQV(6),
     &KX(NEL),KY(NEL),KZ(NEL),ESF(6,NEL),ME(NEL)
	REAL*8 MG(NGL,NGL),MR(6,6),SG1(NGL,NGL),MG1(NGL,NGL)

* APONTADOR
	P(I,J)=3*(I-1)+J

* ZERA O VETOR DE FORCÁS NOS ELEMENTOS
      ESF=0.D0
	F=0.D0
	FEQV=0.D0

* FORMAR MATRIZ DE RIGIDEZ E FORCAS NODAIS EQUIVALENTES
      DO N=1,NEL
	  SELECT CASE (TE(N))  
         CASE (1) 
           CALL PORT2D (SR,R,X,Y,E(N),A(N),IZ(N),NO,N,L,CX,CY,NNO,NEL,
     &                  ME(N),MR)
           FEQV(1)=(QX(N)*CX-QY(N)*CY)*L/2+FP(N)*CX
           FEQV(2)=(QX(N)*CY+QY(N)*CX)*L/2+FP(N)*CY
	     FEQV(3)= QY(N)*L**2/12
           FEQV(4)=(QX(N)*CX-QY(N)*CY)*L/2-FP(N)*CX
           FEQV(5)=(QX(N)*CY+QY(N)*CX)*L/2-FP(N)*CY
	     FEQV(6)=-QY(N)*L**2/12
	   CASE (2) 
           CALL TREL2D (SR,R,X,Y,E(N),A(N),NO,N,CX,CY,NNO,NEL,ME(N),MR)  
           FEQV(1)= FP(N)*CX
           FEQV(2)= FP(N)*CY
	     FEQV(3)= 0.
           FEQV(4)= -FP(N)*CX
           FEQV(5)= -FP(N)*CY
	     FEQV(6)= 0.
	   CASE (3)
	     CALL MOLA (SR,KX,KY,KZ)
	   END SELECT

* ADICIONAR MATRIZ DE RIGIDEZ DO ELEMENTO NA MATRIZ GLOBAL
	  DO I=1,6
	    DO J=1,6
	      DO K=1,6
              SG(G(N,I),G(N,J)) = SG(G(N,I),G(N,J)) + R(K,I)*SR(K,J)
            END DO
          END DO
        END DO      

* ADICIONAR MATRIZ DE MASSA DO ELEMENTO NA MATRIZ GLOBAL
	  DO I=1,6
	    DO J=1,6
	      DO K=1,6
              MG(G(N,I),G(N,J)) = MG(G(N,I),G(N,J)) + R(K,I)*MR(K,J)
            END DO
          END DO
        END DO

* ADICIONAR FORCAS NODAIS EQUIVALENTES DO ELEMENTO EM {F}
	  DO I=1,6 
          F(G(N,I))=F(G(N,I))+FEQV(I)
        END DO
      END DO

* ADICIONAR FORCAS NODAIS NO VETOR DE FORÇAS {F}
      DO I=1,NNO
        DO J=1,GLN
          F(P(I,J))= F(P(I,J)) + FA(I,J)
        END DO
	END DO


* MATRIZES UTILIZADAS NA OBTENCAO DOS ESFORCOS
      DO I=1,NGL
	  DO J=1,NGL
          SG1(I,J)=SG(I,J)
	    MG1(I,J)=MG(I,J)
	  END DO
	END DO

* GRAVAR [SG],-{F} E IMPOR VÍNCULOS COM A TÉCNICA DE 1 E 0
	WRITE (3) SG,-F
	DO I=1,NNO
      DO J=1,3
      IF (IV(I,J).EQ.1) THEN
        DO 20 K=1,NGL
      	SG(K,P(I,J))=0.
   20     SG(P(I,J),K)=0.
        SG(P(I,J),P(I,J))=1.
        F(P(I,J))=0.
      ENDIF
      ENDDO
	ENDDO

* GRAVAR [MG] E IMPOR VÍNCULOS COM A TÉCNICA DO 1E-10
	WRITE (3) MG
	DO I=1,NNO
      DO J=1,3
      IF (IV(I,J).EQ.1) THEN
        DO 30 K=1,NGL
      	MG(K,P(I,J))=0.
   30     MG(P(I,J),K)=0.
        MG(P(I,J),P(I,J))=10E-10
      ENDIF
      ENDDO
	ENDDO

 	END
	SUBROUTINE SKEWNESS (N,V,SK)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     DESVIOP: CALCULA O COEF. DE ASSIMETRIA DE UM CONJUNTO DE PONTOS
C     AUTOR: SAGRILO (12/05/98)
C
C     PARAMETROS:
C
C                N  - No. DE PONTOS
C                V  - VETOR COM OS N PONTOS
C                SK - COEFIECIENTE DE ASSIMETRIA
C
C----------------------------------------------------------------------
	DIMENSION V(1)
C
C-----REMOVE OS ZEROS DO CÁLCULO
      M=N
	DO I = 1, N
	   IF (V(I).EQ.0.D0) THEN
	   M=M-1
         ENDIF
	ENDDO
C--------------------------------

      CALL DESVIOP(N,V,DP)
	CALL MEDIA(N,V,XM)
	SK = 0.0D0
	DO I = 1, N
	   SK = SK + (V(I)-XM)**3
	ENDDO
	XN  = DFLOAT(M)
	SK = SK/XN
	IF (DP.GT.0.D0) THEN
	   SK = SK/(DP**3)
	ELSE
	   SK = 0.D0
	ENDIF
C
	RETURN
	END
      subroutine solve ( a, b, n, d )
      implicit double precision (a-h,o-z)
c------------------------------------------------------------------------
c----solver p/ matrizes nao-simetricas
c
c----entrada :
c             a : matriz dos coeficientes
c             b : vetor independente
c             n : dimensao do problema
c             f : matrix fi diagonal
c             is: indicador para singularidade ( is>= 1 severo)
c----saida :
c             b : solucao do sistema
c             d : indicador de singularidade (0=sing. e 1=nao sing.)
c
c------------------------------------------------------------------------
      dimension a(n,n), b(n)
c
      nu = n - 1
      do 100 k = 1, nu
         ku = k + 1
         c  = a(k,k)
         if (abs(c) - .000001) 1,1,3
1        do 7 j = ku, n
c
c-- rearranjo para nao haver zeros na diagonal
c
            if ( abs(a(j,k)) - .0001) 7,7,5
5           do 6, l= k, n
               c      = a(k,l)
               a(k,l) = a(j,l)
               a(j,l) = c
6           continue
            c    = b(k)
            b(k) = b(j)
            b(j) = c
            c    = a(k,k)
            goto 3
7        continue
8        write (6,2) k
         d= 0.0
2        format (' **** singularidade na linha =',i5,' ****')
         goto 300
3        c = a(k,k)
c
c-- divisao da linha pela diagonal
c
        do 4 j = ku, n
           a(k,j) = a(k,j)/c
4       continue
        b(k) = b(k)/c
c
c-- elimanacao do termo desconhecido da linha i
c
        do 10 i = ku, n
           c = a(i,k)
           do 9 j = ku,n
              a(i,j) = a(i,j) - c*a(k,j)
9          continue
           b(i) = b(i) - c*b(k)
10      continue
100   continue
c
c-- calcular ultimo desconhecido
c
c     if (abs(a(n,n)) - .0001 .lt. .0001 ) then
      if (abs(a(n,n)) - .000001 .lt. .000001 ) then
         write (6,2) k
         d= 0.0
         goto 300
      endif
      b(n) = b(n)/a(n,n)
c
c-- retrosubstituicao
c
      do 200 l = 1, nu
         k = n-l
         ku = k + 1
         do 201 j = ku, n
            b(k) = b(k) - a(k,j)*b(j)
201      continue
200   continue
c
      d= 1.0
c
300   return
      end
	SUBROUTINE SORT (N,V)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     MEDIA: ORDENA OS VALORES DO MENOR PARA O MAIOR
C     AUTOR: SAGRILO 25/04
C
C     PARAMETROS:
C
C                N  - No. DE PONTOS
C                V  - VETOR COM OS N PONTOS
C
C----------------------------------------------------------------------
	DIMENSION V(1)
C
	DO I = 1, N
	   XMIN = 9999.E+30
	   XI = V(I)
	   DO J = I, N
	      IF (V(J).LT.XMIN) THEN
	          XMIN = V(J)
	          IMIN = J
	      ENDIF
	   ENDDO
	   V(I)    = V(IMIN) 
	   V(IMIN) = XI
	ENDDO
C
	RETURN
	END
      SUBROUTINE SPECTWIND (NSIMUL,NSTEP,T3H,WIND,ITW,DT,AREAW,NS)

	IMPLICIT REAL*8 (A-H,O-Z)
	CHARACTER VGFSN
	REAL*8 ISE(NSIMUL),WIND(NSTEP)
	REAL*8 Lr,ISEED
	REAL*8,ALLOCATABLE::WN(:),FTN(:),AN(:)

C-----LEITURA DO ARQUIVO DE VENTO NA PRIMEIRA SIMULAÇÃO

C	IF (NS.EQ.1) THEN

      INP = 50
	ITM = 70
      CALL BLRMRK(ITM,INP)
	READ(50,*) IESP
	WRITE(60,132) IESP

132   FORMAT (T5,'SPECTRUM TYPE = ',I5,' (<=1 : HARRIS)',/,
     *        T5,'                ',5X,' (>=2 : NOT PROVIDED)',//)

      IF (IESP.LE.1) THEN

C-----ESPECTRO HARRIS

         READ(50,*) VR
	   WRITE(60,133) VR
133      FORMAT(T5,'VR (M/S)   =',F12.5,/)

	   READ(50,*) NW
	   WRITE(60,*)'DIVISOES DO ESPECTRO: ',NW
         ALLOCATE(AN(NW))
	   IF (NW.GT.5000) THEN 
	   WRITE(*,*) 'NUMERO DE DIVISOES DO ESPECTRO MAIOR QUE 5000'
	   STOP
	   ENDIF
      ELSE
      GOTO 139
	ENDIF
C ----SEMENTES PARA ANÁLISE DE VENTO ALEATÓRIA
	 
	   WRITE(60,136)
	   READ (50,*) ISEED
	   DO I = 1, NSIMUL
	      ISE(I) = ISEED * I
            WRITE(60,137) I, ISE(I)
	   ENDDO

136    FORMAT (/,T5,'SEEDs PARA GERACAO DAS FASES ALEATORIAS',/) 
137    FORMAT (T5,'SIMUL N0 = ', I5,'    ','SEED =', G12.5)   

C-----LEITURA DE PARAMETROS

	READ (50,*) AREAW, NOW, Cmi, Lr
	IF (NOW.EQ.0)  THEN
	WRITE(60,*) 'NÓ = 0; NÃO SERÁ CONSIDERADA CARGA DE VENTO'
	GO TO 139
	ENDIF
	WRITE(60,138) AREAW, NOW, Cmi, Lr
138	FORMAT(//,T5,'AREA OBSTRUÇÃO (METERS^2)              = ',G12.5,/,
     *          T5,'NÓ PARA SIMULAÇÃO DA POSIÇÃO DO ROTOR  = ',G12.5,/,
     *          T5,'COEFICIENTE ARRASTO SUPERFÍCIE DO MAR  = ',F12.3,/,
     *          T5,'ESCALA DE COMPRIMENTO PARA TURBULÊNCIA = ',G12.5)

C ----SETA VALORES INICIAIS

	PI = DACOS(-1.0D0)
	   WI = 0.00D0
	   WF = 5.00D0
	DW = (WF-WI)/DFLOAT(NW)
	AREASP = 0.D0
	AREAS2 = 0.D0
	AREAS4 = 0.D0

C--------PARAMETROS DO ESPECTRO

      DO I = 1, NW
         WA = DFLOAT(I-1)*DW + WI
	   WB = DFLOAT(I)*DW + WI
	   WIN = (WA+WB)/2.0D0                                              
            IF (WIN.GT.0.1) THEN
               CALL HARRIS ( VR, Cmi, Lr, WIN, SN )
            ELSE
               SN = 0.0D0
            ENDIF
         AW = (SN*2.D0*DW)**.5
         AREASP = AREASP + SN*DW
	   AREAS2 = AREAS2 + SN*DW*WIN*WIN
	   AREAS4 = AREAS4 + SN*DW*WIN*WIN*WIN*WIN
	   AN(I) = AW
	ENDDO	   
	F0 = (1.D0/(2.D0*PI))*DSQRT(AREAS2/AREASP)
	FM = (1.D0/(2.D0*PI))*DSQRT(AREAS4/AREAS2)
	FLB = DSQRT(1.D0-(AREAS2*AREAS2/(AREASP*AREAS4)))
	XK = AREAS2/(DSQRT(AREAS4))

	WRITE (60,150) DSQRT(AREASP), F0, FM, FLB, 
     *              DSQRT(AREAS2), DSQRT(AREAS4)

150   FORMAT (//,T5,'PARAMETERS of WIND VELOCITY',//,
     *           T5,'STANDARD DEV. (SPECTRUM)              = ',E12.5,/,
     *           T5,'ZERO UPCROSSING FREQ. (SPECTRUM)      = ',E12.5,/,
     *           T5,'PEAKS FREQUENCY (SPECTRUM)            = ',E12.5,/,
     *           T5,'BANDWIDTH FACTOR                      = ',E12.5,//,
     *           T5,'WIND ACCELERATION STD. DEV.           = ',E12.5,/,
     *           T5,'2ND DERIVATE STD. DEV.                = ',E12.5,//)

C-----T3H => LEITURA ANTERIOR (10800-3H;21600-6H)
C-----VELOCIDADE DE VENTO
         XMPV = DSQRT(AREASP*2.D0*DLOG(F0*T3H))
	   ALFA = DSQRT(2.D0*DLOG(F0*T3H)/AREASP)
	   DPT  = PI/(ALFA*DSQRT(6.D0))
	   XMT = XMPV + 0.5772D0/ALFA

      WRITE(60,63)T3H/3600,XMT, DPT, XMPV
63    FORMAT(//,T5,'THEORETICAL RESULTS FOR WIND VELOCITY ',F9.2
     *          ,' H',//,T5,'EXTREME EXPECTED VALUE      = ',F12.5,/,
     *          T5,'EXTREME STANDARD DEVIATION  = ',F12.5,/,
     *          T5,'EXTREME MOST PROBABLE VALUE = ',F12.5,// )

C--------PROCESSO DE OBTENCAO DOS PARAMETROS ESTATISTICOS PELO ESPECTRO PARA ACELERAÇÃO 

         XMPV = (AREAS2*2.D0*DLOG(F0*T3H))
	   ALFA = 1.D0/(2.D0*AREAS2)
	   DPT  = PI/(ALFA*DSQRT(6.D0))
	   XMT = XMPV + 0.5772D0/ALFA
      WRITE(60,64)T3H/3600,XMT, DPT, XMPV
64    FORMAT(//,T5,'THEORETICAL RESULTS FOR WIND ACCELERATION ',F9.2
     *          ,' H',//,T5,'EXTREME EXPECTED VALUE      = ',F12.5,/,
     *          T5,'EXTREME STANDARD DEVIATION  = ',F12.5,/,
     *          T5,'EXTREME MOST PROBABLE VALUE = ',F12.5,// )

C--------PROCESSO DE OBTENCAO DOS PARAMETROS ESTATISTICOS PELO ESPECTRO PARA ACELERAÇÃO 

         FATOR = DSQRT(AREAS4)
	   XLIM = 1.D0/(2.D0*XK)
	   XNP = FM*T3H
	   FEX  = 1.D0 -(1.D0/XNP)
	   FCL = 1.D0 - DEXP(-0.5D0*XLIM*XLIM)
	   IF (FEX.LE.FCL) THEN
	      XMPV = DSQRT(-2.D0*DLOG(1.D0-FEX))
	   ELSE
	      XMPV = -(DLOG(1.D0-FEX))*2.D0*XK + (1.D0/(4.D0*XK))
	   ENDIF
	   XMPV = XMPV*FATOR	   

      WRITE(60,65)T3H/3600,XMT, DPT, XMPV
65    FORMAT(//,T5,'THEORETICAL RESULTS FOR WIND 2ND DERIVATE ',F9.2
     *          ,' H',//,T5,'EXTREME EXPECTED VALUE      = ',F12.5,/,
     *          T5,'EXTREME STANDARD DEVIATION  = ',F12.5,/,
     *          T5,'EXTREME MOST PROBABLE VALUE = ',F12.5,// )

C-----LEITURA DO TIPO DE APLICAÇÃO DA FORÇA
	READ(50,*) ITW

C-----NÃO LEITURA DO ARQUIVO SE SIMULAÇÃO <> 1
C	ENDIF

C-----INÍCIO DO PROCESSO DE SIMULACAO INDIVIDUAL DE TODO O PROCESSO ALEATORIO
	   ALLOCATE (WN(NW),FTN(NW))

	   WN=0.D0
	   FTN=0.D0
	   ISEED = ISE(NS)
         CALL GERAFA ( ISEED, NW, FTN )
	   ISEED=0.D0
         DO I = 1, NW
            WA = DFLOAT(I-1)*DW + WI
	      CALL DRNUN(1,FA)
	      WN(I) = WA + DW*FA
	   ENDDO	   

C-----GERACAO DA VELOCIDADE DE VENTO LINEAR USANDO NUMEROS COMPLEXOS

C--------VELOCIDADE LINEAR
	   WIND=0.D0
         CALL GERACMPLX (NW,NSTEP,WN,FTN,AN,DT,WIND,1)
	   WIND=WIND+VR

C---------ESCREVE VELOCIDADE DE VENTO

      OPEN(112,FILE='VENTO.SAI',STATUS='UNKNOWN')
	WRITE(112,*)
      WRITE(112,*) 'SIMULACAO NUMERO',NS
	WRITE(112,*)
	    DO I=1,NSTEP
	      WRITE(112,203) (I-1)*DT,WIND(I)
  203       FORMAT(2(F15.5))
		ENDDO

	DEALLOCATE (WN,FTN,AN)

C---------

139	END SUBROUTINE SPECTWIND
      SUBROUTINE TERMOSTF (NW,WN,H,BN,BP)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C
C     Transfer Functions for Second-Order Irregular Waves
C     PAPER: 2010 Agarwal & Manuel
C
C       PARAMETROS:
C               INPUT:          
C                  NW     - NUMERO DE FREQUENCIAS
C                  WN     - FREQUENCIAS DISCRETAS
C			  OUTPUT:
C				 BN,BP  - TRANSFER FUNCTIONS
C
C----------------------------------------------------------------------
C
	DOUBLEPRECISION,ALLOCATABLE,DIMENSION(:,:) :: KMNN,KMNP
	DOUBLEPRECISION,ALLOCATABLE,DIMENSION(:,:) :: DMNN,DMNP
	DOUBLEPRECISION BN(NW,NW),BP(NW,NW)
	DOUBLEPRECISION KAP
	DOUBLEPRECISION K(NW),WN(NW),R(NW)
C
	ALLOCATE(KMNN(NW,NW),KMNP(NW,NW))
	ALLOCATE(DMNN(NW,NW),DMNP(NW,NW))
C
C	DEFINICAO DO VALOR DA GRAVIDADE
	G = 9.81
C
C	DEFINICAO DA TOLERANCIA
	TOL=0.001
C
C
C	RESOLUCAO DA EQUACAO DA DISPERSAO PARA AS DIFERENTES FREQUENCIAS
C
	DO I=1,NW

	KAP=0.0001
	DO WHILE (DABS((WN(I)**2)-G*KAP*TANH(KAP*H)).GE.TOL)
	KAP=KAP+0.0001
	END DO

	K(I)=KAP
	END DO

C
C	DEFINICAO DE RM & RN
	DO I=1,NW
	R(I) = K(I)*TANH(K(I)*H)
	ENDDO
C
C	ZERANDO AS MATRIZES
	KMNN=0
	KMNP=0
	DMNN=0
	DMNP=0
	BN=0
	BP=0
C
C	DEFINICAO DE DMN- & DMN+
C
	DO M=1,NW
	  DO N=1,NW

	KMNN(M,N) = DABS(K(M)-K(N))+1.E-12
	KMNP(M,N) = K(M)+K(N)

C	DMNN(M,N)=((DSQRT(R(M))-DSQRT(R(N)))*(DSQRT(R(N))*((K(M)**2)-(
C     *         R(M)**2))-DSQRT(R(M))*((K(N)**2)-(R(N)**2)))/(((DSQRT
C     *         (R(M))-DSQRT(R(N)))**2)-KMNN(M,N)*TANH(KMNN(M,N)*H))) +
C     *         (2*((DSQRT(R(M))-DSQRT(R(N)))**2)*(K(M)*K(N)+R(M)*
C     *         R(N)))/(((DSQRT(R(M))-DSQRT(R(N)))**2)-KMNN(M,N)*TANH(
C     *         KMNN(M,N)*H))

C	DMNP(M,N)=((DSQRT(R(M))+DSQRT(R(N)))*(DSQRT(R(N))*((K(M)**2)-(
C     *         R(M)**2))+DSQRT(R(M))*((K(N)**2)-(R(N)**2)))/(((DSQRT
C     *         (R(M))+DSQRT(R(N)))**2)-KMNP(M,N)*TANH(KMNP(M,N)*H))) + 
C     *         (2*((DSQRT(R(M))+DSQRT(R(N)))**2)*(K(M)*K(N)-R(M)*
C     *         R(N)))/(((DSQRT(R(M))+DSQRT(R(N)))**2)-KMNP(M,N)*TANH(
C     *         KMNP(M,N)*H))

      DMNP(M,N) = ((R(M)**.5+R(N)**.5)*((R(N)**.5)*(K(M)**2-R(M)**2)+(R
     *            (M)**.5)*(K(N)**2-R(N)**2)) + 
     *            2*(K(M)*K(N)-R(M)*R(N))*(R(M)**.5+R(N)**.5)**2)/
     *            (((R(M)**.5+R(N)**.5)**2)-KMNP(M,N)*TANH(KMNP(M,N)*H))

      DMNN(M,N) = ((R(M)**.5-R(N)**.5)*((R(N)**.5)*(K(M)**2-R(M)**2)-(R
     *            (M)**.5)*(K(N)**2-R(N)**2)) + 
     *            2*(K(M)*K(N)+R(M)*R(N))*(R(M)**.5-R(N)**.5)**2)/
     *            (((R(M)**.5-R(N)**.5)**2)-KMNN(M,N)*TANH(KMNN(M,N)*H))

C	DEFINICAO DE BMN- & BMN+ (DENTRO DO LOOP)

C	BN(M,N) = 0.25*(R(M)+R(N)+(DMNN(M,N)-(K(M)*K(N)+R(M)*R(N)))/(SQRT
C     *          (R(M)*R(N))))

C	BP(M,N) = 0.25*(R(M)+R(N)+(DMNP(M,N)-(K(M)*K(N)-R(M)*R(N)))/(SQRT
C     *          (R(M)*R(N))))
	
	BP(M,N) = 0.25*(R(M)+R(N)) + 0.25*DMNP(M,N)/(R(M)*R(N))**0.5 - 
     *          0.25*(K(M)*K(N)-R(M)*R(N))/(R(M)*R(N))**0.5

      BN(M,N) = 0.25*(R(M)+R(N)) + 0.25*DMNN(M,N)/(R(M)*R(N))**0.5 - 
     *          0.25*(K(M)*K(N)+R(M)*R(N))/(R(M)*R(N))**0.5

	  ENDDO
	ENDDO
C
	DEALLOCATE(KMNN,KMNP,DMNN,DMNP)
	RETURN
	END
C************************************************************************
* FORMAÇÃO DAS MATRIZES DE RIGIDEZ E DE ROTAÇÃO DO ELEM. TRELIÇA PLANA *
************************************************************************
* VARIÁVEIS LOCAIS:                                                    *
*  I,J,K... CONTADORES                                                 *
*  N....... NÚMERO DO N-ÉSIMO ELEMENTO CONSIDERADO                     *
*  R....... MATRIZ DE ROTAÇÃO DO ELEMENTO                              *
*  SR...... MATRIZ DO ELEMENTO RESULTANTE DO PRODUTO [S].[R]           *
*  L....... COMPRIMENTO DE UM ELEMENTO                                 *
*  CX,CY... COSSENOS DIRETORES DA DIREÇÃO DE UM ELEMENTO               *
*  DX,DY... PROJEÇÕES DE UM ELEMENTO NAS DIREÇÕES X E Y                *
*  S....... MATRIZ DE RIGIDEZ DO ELEMENTO                              *
*  ME...... MASSA ESPECIFICA DO ELEMENTO                               *
*  M....... MATRIZ DE MASSA DO ELEMENTO                                *
*  MR...... MATRIZ DO ELEMENTO RESULTANTE DO PRODUTO [M].[R]           *
************************************************************************
*-----------------------------------------------------------------------
      SUBROUTINE TREL2D (SR,R,X,Y,E,A,NO,N,CX,CY,NNO,NEL,ME,MR)                      
*-----------------------------------------------------------------------
* DEFINIÇÃO DAS VARIÁVEIS UTILIZADAS NA SUB-ROTINA
 	IMPLICIT NONE
	INTEGER NEL,NNO,NO(2,NEL),N,I,J,K
      REAL*8 X(NNO),Y(NNO),E,A,S(6,6),R(6,6),SR(6,6),L,CX,CY,DX,DY
	REAL*8 M(6,6),ME,MR(6,6)

* PROJEÇÕES (DX,DY), COMPRIMENTO (L) E COSSENOS DIRETORES (CX,CY)
      DX=X(NO(2,N))-X(NO(1,N))
      DY=Y(NO(2,N))-Y(NO(1,N))
      L=SQRT(DX**2+DY**2)
      CX=DX/L
      CY=DY/L

* MATRIZ DE ROTAÇÃO [R]
      R=0.
      R(1,1) = CX
      R(1,2) = CY
      R(2,1) =-CY
      R(2,2) = CX
      R(3,3) = 1
      R(4,4) = CX
      R(4,5) = CY
      R(5,4) =-CY
      R(5,5) = CX
      R(6,6) = 1

* MATRIZ [S]
      S=0.
      S(1,1) = E*A/L
      S(1,4) =-E*A/L
      S(4,1) =-E*A/L
      S(4,4) = E*A/L

*PRODUTO [S].[R]
      SR=0.
      DO 15 I=1,6
      DO 15 J=1,6
      DO 15 K=1,6
   15 SR(I,J) = SR(I,J) + S(I,K)*R(K,J)


* MATRIZ DE MASSA DO ELEMENTO DE TRELICA - PARTE SUPERIOR DE [M]
      M=0.
	M(1,1)=((ME*A)*L/420)*(140)
	M(1,4)=((ME*A)*L/420)*(70)
	M(2,2)=((ME*A)*L/420)*(140)
	M(2,4)=((ME*A)*L/420)*(70)
	M(4,4)=((ME*A)*L/420)*(140)
	M(5,5)=((ME*A)*L/420)*(140)

* PARTE TRIANGULAR INFERIOR DE [M]
      DO 12 I=2,6
      DO 12 J=1,(I-1)
   12 M(I,J)=M(J,I)

* PRODUTO [M].[R]
      MR=0.
      DO 20 I=1,6
      DO 20 J=1,6
      DO 20 K=1,6
   20 MR(I,J) = MR(I,J) + M(I,K)*R(K,J)

      END 

      SUBROUTINE WFIT1 (XME,XDP,XK,XL,XU,WMOM)
C     USE MSIMSL - removed for gfortran portability
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     WFIT1 - FITTING WEIBULL PARAMETS TROUGH METOD OF MOMENTS
C			- WITHOUT CONSIDERING SKEWNEES : LOCATION PARAMETER = 0.0
C     AUTOR : LUIS V. S. SAGRILO (14/05/98)
C
C     PARAMETROS : XME - MEAN VALUE
C                  XDP - STANDARD DEVAITION
C				 XK  - SHAPE PARAMETER
C				 XL  - SCALE PARAMETER
C                  XU  - LOCATION PARAMETER
C                  WMOM- .TRUE. SE CONVERGIU .FALSE. OTHERWISE
C
C----------------------------------------------------------------------
C
      LOGICAL WMOM
	IF ( XME.LE.0.0 ) THEN
	   WRITE (6,100) XME
	   WMOM = .FALSE.
	   RETURN
	ENDIF
100   FORMAT (/,T5,'ERROR MESSAGE',//,
     *          T5,'THE MEAN VALUE MUST BE LARGER THAN ZERO',/,
     *          T5,'FOR THE  WEIBULL DISTRIBUTION',T1,
     *          T5,'INPUT VALUE = ', E12.5,//,
     *          T5,'****  EXECUTION STOPPED ****')	       
	CV = XDP/XME
      Y1 = 0.10D0
      Y2 = 20.00D0
      DO M = 1, 50000
         Y = (Y1+Y2)/2.D0
         A =  1.D0+ 2.D0/Y
         B =  1.D0+ 1.D0/Y
         A = DGAMMA( A )
         B = DGAMMA( B )
         B2= B*B
         CVA = DSQRT(A/B2 - 1.D0)
         RAT = CVA/ABS(CV)
         IF (RAT.LE.1.00001D0 .AND. RAT.GE. 0.99999D0) then
            GOTO 21
         ELSE
            IF ( CVA .LT. CV ) Y2 = Y
            IF ( CVA .GT. CV ) Y1 = Y
         ENDIF
      ENDDO
      WMOM=.FALSE.
	RETURN
C
21    XK = Y
      XL = XME/B
	XU = 0.0D0
      WMOM = .TRUE.
	RETURN
	END
      SUBROUTINE WFIT2 (XME,XDP,XSKP,XK,XL,XU, POT)
C     USE MSIMSL - removed for gfortran portability
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     WFIT2 - FITTING WEIBULL PARAMETS THROUGH METHOD OF MOMENTS
C		    CONSIDERING SKEWNESS : LOCATION PARAMETER = XU
C     AUTOR : LUIS V. S. SAGRILO (14/05/98)
C
C     PARAMETROS : XME - MEAN VALUE
C                  XDP - STANDARD DEVIATION
C                  XSKP- COEF. DE SKEWNESS
C				 XK  - SHAPE PARAMETER
C				 XL  - SCALE PARAMETER
C                  XU  - LOCATION PARAMETER
C
C----------------------------------------------------------------------
C
      LOGICAL POT
C
      Y1 =  0.1D0
      Y2 = 100.0D0
      DO M = 1, 50000
         Y = (Y1+Y2)/2.0D0
         A1 =  1.0D0+ 1.0D0/Y
         A2 =  1.0D0+ 2.0D0/Y
	   A3 =  1.0D0+ 3.0D0/Y
         A1 = DGAMMA( A1 )
         A2 = DGAMMA( A2 )
         A3 = DGAMMA( A3 )
C
C	SKEWNESS
C
         SK = (A3+2.0D0*A1*A1*A1-3.0D0*A2*A1)/((A2-A1*A1)**1.5D0)
         RAT = ABS(SK)/ABS(XSKP)
         IF (RAT.LE.1.0000001 .AND. RAT.GE. 0.9999999) then
            GOTO 21
         ELSE
            IF ( SK .LT. XSKP ) Y2 = Y
            IF ( SK .GT. XSKP ) Y1 = Y
         ENDIF
      ENDDO
	POT = .FALSE.
C      WRITE(6,100)
	RETURN 
100   FORMAT(//,5X,' ** IT WAS NOT POSSIBLE TO ESTIMATE WEIBULL-POT',
     *             ' PARAMETERS **',/)
21    XK = Y
C
      XL = XDP / DSQRT(A2-A1*A1)  
	XU = XME - XL * A1
	POT = .TRUE. 
	RETURN
	END
      SUBROUTINE WFIT3 (N,X,CDF,XK,XL,XU)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     WFIT2 - FITTING WEIBULL PARAMETERS - WEIBULL TAIL FITTING
C 
C     AUTOR : LUIS V. S. SAGRILO (15/05/98)
C
C     PARAMETROS : N   - N OF COMPONENTS IN X
C                  X   - SAMPLE OF THE RANDOM VARIABLE
C                  CDF - CUM. PROB. FUNCTION
C				 XK  - SHAPE PARAMETER
C				 XL  - SCALE PARAMETER
C                  XU  - LOCATION PARAMETER
C
C----------------------------------------------------------------------
C
	DIMENSION X(1), CDF(1), XI(50000),YI(50000), XKK(7), XLL(7)
C
C-----FITTING FOR CUM.PROB. GREATER THAN 0.60, 0.65, 0.70, 0.75, 0.80,
C                                        0.85, 0.90
C
      ISOMA = 0
	DO J = 1, 7
	   PT = 0.60D0 + DFLOAT(J-1)*.05D0
C	   PT = 0.75D0 + DFLOAT(J-1)*.015D0
C
C-----SELECTING POINTS
C
	   IV = 0
	   DO I = 1, N
	      IF(CDF(I).GE.PT) THEN
	        IV = IV + 1
	        P = CDF(I)
	        XI(IV) = DLOG(X(I))
	        YI(IV) = DLOG(-DLOG(1.0D0-P))
	      ENDIF
	  ENDDO
	  IF (IV.LT.5) THEN
	     GOTO 100
	  ENDIF
C
C-----LINEAR REGRESSION
C
	  CALL MEDIA(IV,XI,XIM)
	  CALL MEDIA(IV,YI,YIM)
	  A1 = 0.0
	  A2 = 0.0
	  DO I = 1, IV
	     A1 = A1 + (XI(I)-XIM)*(YI(I)-YIM)
	     A2 = A2 + (XI(I)-XIM)*(XI(I)-XIM)
	  ENDDO
C
	  IF (A2.EQ.0.D0) THEN
	     GOTO 100
	  ENDIF
C
	  BETA = A1/A2
	  ALFA = YIM - BETA*XIM
C
C-----WEIBULL PARAMETERS
C
	  XK = BETA
	  XL = DEXP(-(ALFA/BETA))
	  ISOMA = ISOMA + 1
	  XKK(ISOMA) = XK
	  XLL(ISOMA) = XL
100     CONTINUE
	ENDDO
	CALL MEDIA(ISOMA,XKK,XK)
	CALL MEDIA(ISOMA,XLL,XL)
	XU = 0.0
C
	RETURN
	END
      SUBROUTINE WFIT4 (XME,XDP,XKUP,XK,XL,XU, POT)
C     USE MSIMSL - removed for gfortran portability
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     WFIT2 - FITTING WEIBULL PARAMETS THROUGH METHOD OF MOMENTS
C		    CONSIDERING KURTOSIS
C     AUTOR : LUIS V. S. SAGRILO (09/02/2007)
C
C     PARAMETROS : XME - MEAN VALUE
C                  XDP - STANDARD DEVIATION
C                  XKUP- COEF. DE KURTOSIS
C				 XK  - SHAPE PARAMETER
C				 XL  - SCALE PARAMETER
C                  XU  - LOCATION PARAMETER
C
C----------------------------------------------------------------------
C
      LOGICAL POT
C
      IF (XKUP.LT.2.73D0) THEN 
	   XKI = 2.73D0
	ELSE
	   XKI = XKUP
      ENDIF
      Y1 =  0.1D0
      Y2 =  3.6D0
      DO M = 1, 50000
         Y = (Y1+Y2)/2.0D0
         A1 = 1.0D0 + 1.0D0/Y
         A2 = 1.0D0 + 2.0D0/Y
	   A3 = 1.0D0 + 3.0D0/Y
	   A4 = 1.0D0 + 4.0D0/Y
         A1 = DGAMMA( A1 )
         A2 = DGAMMA( A2 )
         A3 = DGAMMA( A3 )
	   A4 = DGAMMA( A4 )
C
C	SKEWNESS
C
         XK = (A4-4.D0*A1*A3+6.D0*A1*A1*A2-3.D0*(A1**4))/((A2-A1*A1)**2)
         RAT = XK/XKI
         IF (RAT.LE.1.0000001 .AND. RAT.GE. 0.9999999) then
            GOTO 21
         ELSE
            IF ( XK .LT. XKI ) Y2 = Y
            IF ( XK .GT. XKI ) Y1 = Y
         ENDIF
      ENDDO
	POT = .FALSE.
C      WRITE(6,100)
	RETURN 
100   FORMAT(//,5X,' ** IT WAS NOT POSSIBLE TO ESTIMATE WEIBULL-4',
     *             ' PARAMETERS **',/)
21    XK = Y
C
      XL = XDP / DSQRT(A2-A1*A1)  
	XU = XME - XL * A1
	POT = .TRUE. 
	RETURN
	END
      SUBROUTINE WFIT5 (N,X,CDF,ALFA,P0)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     WFIT2 - FITTING MORISON FORCE DISTRIBUTION
C 
C     AUTOR : LUIS V. S. SAGRILO (15/05/98)
C
C     PARAMETROS : N   - N OF COMPONENTS IN X
C                  X   - SAMPLE OF THE RANDOM VARIABLE
C                  CDF - CUM. PROB. FUNCTION
C				 XK  - SHAPE PARAMETER
C				 XL  - SCALE PARAMETER
C                  XU  - LOCATION PARAMETER
C
C----------------------------------------------------------------------
C
      PARAMETER (NITER=200)
	DIMENSION X(N), CDF(N), ERRO(NITER), ALF(NITER)
	DIMENSION XI(100000)  , YI(100000) 
C
      ERRO = 9999999.D0
	ALF  = 0.D0
C
      XMAX = 0.D0
      DO I = 1, N
	   XXI = X(I)
	   IF (XMAX.LT.XXI) XMAX = XXI
C	   WRITE(13,*) X(I), CDF(I)
      ENDDO
      VI = 0.D0
	VS = XMAX
      DK = (VS-VI)/DFLOAT(NITER)
C
	DO ITER = 1, NITER
         POI = DK*DFLOAT(ITER)
         ALI = 0.000D0
	   ALS = 3.000D0
	   NV  = 150
	   DA  = (ALS-ALI)/DFLOAT(NV)
	   ERROMIN = 99999999.D0
	   DO IV = 1, NV 
            ALFA =  DA*DFLOAT(IV)
	      ERR = 0.D0
	      DO I = 1, N
	         XJ = X(I)
	         if (cdf(i).gt.0.750) then
	         IF (XJ.LE.POI) THEN
	            FXI = 1.D0 - DEXP(-0.5D0*XJ*XJ/(ALFA*ALFA))
	         ELSE
	            ARG = (POI*(XJ-0.5D0*POI)/(ALFA*ALFA))
	            FXI = 1.D0 - DEXP(-ARG)
	         ENDIF
	         ERR = DABS(FXI-CDF(I)) + ERR
	         endif
	      ENDDO
	      ERROV = ERR/DFLOAT(N)
	      IF (ERROV.LT.ERROMIN) THEN
	         ERROMIN = ERROV
	         ALFOT = ALFA
	      ENDIF
	   ENDDO
	   ERRO(ITER) = ERROMIN
	   ALF(ITER)  = ALFOT	 
35       CONTINUE	        
	ENDDO
C
      ERROM = 9999999.D0
      DO ITER = 1, NITER
	   IF (ERRO(ITER).LT.ERROM) THEN
	      ALFA = ALF(ITER)
	      P0 = DK*DFLOAT(ITER)
	      ERROM = ERRO(ITER)
	   ENDIF
	ENDDO
C
	RETURN
	END
      SUBROUTINE WFIT6 (N,X,CDF,ALFA,P0)
	IMPLICIT REAL*8 (A-H,O-Z)
C----------------------------------------------------------------------
C     WFIT2 - FITTING MORISON FORCE DISTRIBUTION
C 
C     AUTOR : LUIS V. S. SAGRILO (15/05/98)
C
C     PARAMETROS : N   - N OF COMPONENTS IN X
C                  X   - SAMPLE OF THE RANDOM VARIABLE
C                  CDF - CUM. PROB. FUNCTION
C				 XK  - SHAPE PARAMETER
C				 XL  - SCALE PARAMETER
C                  XU  - LOCATION PARAMETER
C
C----------------------------------------------------------------------
C
      PARAMETER (NITER=200)
	DIMENSION X(N), CDF(N), ERRO(NITER), ALF(NITER)
C
      ERRO = 9999999.D0
	ALF  = 0.D0
C
C
      XMAX = 0.D0
	XMIN = 9999999999.D0
      DO I = 1, N
	   XXI = X(I)
	   IF (XMAX.LT.XXI) XMAX = XXI
	   IF (XMIN.GT.XXI) XMIN = XXI
csa	   WRITE(13,*) X(I), CDF(I)
      ENDDO
	XMIN = 0.D0
      VI = XMIN
	VS = XMAX
      DK = (VS-VI)/DFLOAT(NITER)
C
	DO J = 1, NITER
	   POI = DK*(DFLOAT(J)) + XMIN
	   DO I = 1, N
            IF (I.EQ.1) THEN
	         V1 = 0.D0
               Y1 = 0.D0
	      ELSE
	         V1 = X(I-1)
	         Y1 = CDF(I-1)
	      ENDIF
	      V2 = X(I)
	      Y2 = CDF(I)
	      IF (V1.LT.POI.AND.V2.GE.POI) THEN
	         FXI = ((POI-V1)/(V2-V1))*(Y2-Y1)+Y1
	         GOTO 20
	      ENDIF
	   ENDDO
20       CONTINUE
	   ALFA = POI/(DSQRT(-2.D0*DLOG(1.D0-FXI)))
	   ERR = 0.D0
	   NS = 0
	   DO I = 1, N
	      XJ = X(I)
	      IF (CDF(I).GT.0.90D0) THEN
	         NS = NS + 1
	         IF (XJ.LE.POI) THEN
	            FXI = 1.D0 - DEXP(-0.5D0*XJ*XJ/(ALFA*ALFA))
	         ELSE
	            ARG = (POI*(XJ-0.5D0*POI)/(ALFA*ALFA))
	            FXI = 1.D0 - DEXP(-ARG)
	         ENDIF
	         ERR = DABS(FXI-CDF(I)) + ERR
	      ENDIF
	   ENDDO
	   ERROV = ERR/DFLOAT(NS)
	   ERRO(J) = ERROV
	   ALF(J)  = ALFA	 
35       CONTINUE	        
	ENDDO
C
      ERROM = 9999999.D0
      DO I = 1, NITER
	   IF (ERRO(I).LT.ERROM) THEN
	      ALFA = ALF(I)
	      P0 = DFLOAT(I)*DK + XMIN
	      ERROM = ERRO(I)
	   ENDIF
	ENDDO
C
	RETURN
	END
C=======================================================================
C Portable replacements for the two IMSL random-number routines used.
C=======================================================================
      SUBROUTINE RNSET(ISEED)
      IMPLICIT NONE
      INTEGER ISEED,N,I
      INTEGER, ALLOCATABLE :: SEED(:)
      CALL RANDOM_SEED(SIZE=N)
      ALLOCATE(SEED(N))
      DO I=1,N
         SEED(I)=ABS(ISEED)+104729*I
      END DO
      CALL RANDOM_SEED(PUT=SEED)
      DEALLOCATE(SEED)
      RETURN
      END

      SUBROUTINE DRNUN(N,X)
      IMPLICIT NONE
      INTEGER N
      REAL*8 X(N)
      CALL RANDOM_NUMBER(X)
      RETURN
      END
