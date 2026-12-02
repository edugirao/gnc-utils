PROGRAM mec_angle

IMPLICIT none
INTEGER:: i,n
REAL(KIND=8):: pi,c11,c22,c12,c66,a,b
REAL(KIND=8),ALLOCATABLE:: theta(:),y(:),nu(:)
pi=DACOS(-1.0D0)


c11=82.585515258787112
c22=81.013367832619252
c12=66.131156170101988
c66=5.2914722245328676



n=1001
ALLOCATE(theta(n),y(n),nu(n))
OPEN(UNIT=1,FILE='young.dat')
OPEN(UNIT=2,FILE='poisson.dat')
WRITE(1,*) n
WRITE(2,*) n
DO i=1,n
  theta(i)=2.0D0*pi*DFLOAT(i-1)/DFLOAT(n-1)
  a=(DSIN(theta(i)))**2
  b=(DCOS(theta(i)))**2
  y(i)=(c11*c22-c12**2)/(c11*a*a+c22*b*b+((c11*c22-c12**2)/c66-2.0D0*c12)*a*b)
!   nu(i)=(c12*(a*a+b*b)-(c11+c22-(c11*c22-c12**2)/c66)*a*b)/(c11*a*a+c22*b*b+(c11*c22-c12**2)/c66-2.0D0*c12*a*b)
  nu(i)=(c12*(a*a+b*b)-(c11+c22-(c11*c22-c12**2)/c66)*a*b)/(c11*a*a+c22*b*b+((c11*c22-c12**2)/c66-2.0D0*c12)*a*b)
  WRITE(1,*) theta(i),y(i)
  WRITE(2,*) theta(i),nu(i)
END DO
WRITE(1,*) 
WRITE(2,*) 
CLOSE(UNIT=1)
CLOSE(UNIT=2)

END PROGRAM mec_angle
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
