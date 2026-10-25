*-----------------------------------------------------------------------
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