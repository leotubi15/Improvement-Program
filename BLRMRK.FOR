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
