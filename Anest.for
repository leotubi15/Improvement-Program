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