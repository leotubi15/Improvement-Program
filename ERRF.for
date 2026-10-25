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
