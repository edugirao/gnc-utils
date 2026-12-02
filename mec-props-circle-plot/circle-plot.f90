PROGRAM ribbon

IMPLICIT none
INTEGER:: i,j,n,ntx,nty
REAL(KIND=8):: pi,alpha,beta,dy,ylim1,ymax,side,ylim2,x
REAL(KIND=8),ALLOCATABLE:: theta(:),y1(:),y2(:),d(:,:)
CHARACTER*23:: pov_command
CHARACTER*3:: string
CHARACTER*4:: string4
pi=DACOS(-1.0D0)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Reading data 1
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
OPEN(UNIT=1,FILE='young.dat')
READ(1,*) n
ALLOCATE(theta(n),y1(n))
DO i=1,n
  READ(1,*) theta(i),y1(i)
END DO
CLOSE(UNIT=1)
! Maximal data value
ymax=MAXVAL(y1)
WRITE(*,*) 'ymax1=',ymax

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Reading data 2
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
OPEN(UNIT=2,FILE='poisson.dat')
READ(2,*) n
ALLOCATE(y2(n))
DO i=1,n
  READ(2,*) theta(i),y2(i)
END DO
CLOSE(UNIT=2)
! Maximal data value
ymax=MAXVAL(y2)
WRITE(*,*) 'ymax2=',ymax


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Plot details
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
OPEN(UNIT=1,FILE='plot-details.inf')
! Number of angle ticks
WRITE(*,*) 'Enter ntx'
READ(1,*) ntx
! Data tick interval
WRITE(*,*) 'Enter nty'
READ(1,*) nty
! Data tick increment
dy=1.0D0/DFLOAT(nty)
! PLot limit value for dataset 1
WRITE(*,*) 'Enter ylim1'
READ(1,*) ylim1
! Rescaling dataset 1
y1=y1/ylim1
! PLot limit value for dataset 2
WRITE(*,*) 'Enter ylim2'
READ(1,*) ylim2
! Rescaling dataset 1
y2=y2/ylim2
! Lateral displacement for vertical bar
READ(1,*) side
CLOSE(UNIT=1)


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! POV header
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
pov_command='povray +W4000 +H2500 -D'
OPEN(UNIT=1,FILE='polar-plot.pov')
WRITE(1,*) '#include "transforms.inc"'
WRITE(1,*) 'camera {'
WRITE(1,*) 'orthographic'
WRITE(1,*) '  location <0,0,10>'
WRITE(1,*) '  look_at <0,0,0>'
WRITE(1,*) '  up <2.5,0,0>'
WRITE(1,*) '  right <0,4.0,0>'
WRITE(1,*) '}'                                                               !!!
WRITE(1,*) 'light_source {<0,0,20>'
WRITE(1,*) '  color rgb<1.000, 1.000, 1.000>'                                !!!
WRITE(1,*) '  parallel'                                                      !!!
WRITE(1,*) '  point_at <0.0, 0.0, 0.0>'                                      !!!
WRITE(1,*) '}'                                                               !!!
WRITE(1,*) 'background {'                                                    !!!
WRITE(1,*) '  color rgb<1.000, 1.000, 1.000>'                                !!!
WRITE(1,*) '}'                                                               !!!
WRITE(1,*) '#default { texture {'                                            !!!
WRITE(1,*) ' finish { ambient 0.000 diffuse 0.650 phong', &                  !!!
&' 0.1 phong_size 40.000 specular 0.500 }'                                   !!!
WRITE(1,*) '} }'                                                             !!!
WRITE(1,*) '#include "textures.inc"'

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Plot circular grid
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Displacements for angle labels
ALLOCATE(d(ntx,2))
d(:,1)=0.07
d(:,2)=0.043
DO i=1,ntx
  IF((i-1)*360/ntx.eq.60) d(i,1)=0.07
  IF((i-1)*360/ntx.eq.60) d(i,2)=0.065
  IF((i-1)*360/ntx.eq.90) d(i,1)=0.07
  IF((i-1)*360/ntx.eq.90) d(i,2)=0.075  
  IF((i-1)*360/ntx.eq.120) d(i,1)=0.1
  IF((i-1)*360/ntx.eq.120) d(i,2)=0.065    
  IF((i-1)*360/ntx.eq.150) d(i,1)=0.1
  IF((i-1)*360/ntx.eq.150) d(i,2)=0.043
  IF((i-1)*360/ntx.eq.180) d(i,1)=0.145
  IF((i-1)*360/ntx.eq.180) d(i,2)=0.043
  IF((i-1)*360/ntx.eq.210) d(i,1)=0.15
  IF((i-1)*360/ntx.eq.210) d(i,2)=0.025
  IF((i-1)*360/ntx.eq.240) d(i,1)=0.145
  IF((i-1)*360/ntx.eq.240) d(i,2)=0.015  
  IF((i-1)*360/ntx.eq.270) d(i,1)=0.1
  IF((i-1)*360/ntx.eq.270) d(i,2)=0.005    
  IF((i-1)*360/ntx.eq.300) d(i,1)=0.05
  IF((i-1)*360/ntx.eq.300) d(i,2)=0.015    
  IF((i-1)*360/ntx.eq.330) d(i,1)=0.08
  IF((i-1)*360/ntx.eq.330) d(i,2)=0.025  
END DO
! Making the x ticks
WRITE(1,*) 'union {'
DO i=1,ntx
  ! x tick
  alpha=2.0D0*pi*DFLOAT(i-1)/DFLOAT(ntx)
  WRITE(1,*) 'cylinder {<0,0,0>,'
  WRITE(1,*) '<',DCOS(alpha),',',DSIN(alpha),',0>,',0.002
  WRITE(1,*) '}'
  ! angle label
  WRITE(string,'(I3)') (i-1)*360/ntx
  WRITE(1,*) 'text{'
  WRITE(1,*) '   ttf "arial.ttf",'
  WRITE(1,*) '   "'//TRIM(ADJUSTL(string))//'",1.0, 0'
  WRITE(1,*) '   texture{              '
  WRITE(1,*) '     pigment{color rgb<0,0,0>}'
  WRITE(1,*) '     finish{reflection <0.0,0.0,0.0> specular 0}        '
  WRITE(1,*) '          }                      '
  WRITE(1,*) ' scale 0.12'
  WRITE(1,*) '   rotate<0,0,0>           '
  WRITE(1,*) '   translate<',1.12*DCOS(alpha)-d(i,1),',',1.12*DSIN(alpha)-d(i,2),',',0.0,'> '
  WRITE(1,*) '}          '
  ! Degree symbol
  x=0.2
  IF((i-1)*360/ntx.lt.100) x=0.14
  IF((i-1)*360/ntx.lt.10) x=0.075
  WRITE(1,*) 'text{'
  WRITE(1,*) '   ttf "arial.ttf",'
  WRITE(1,*) '   "o",1.0, 0'
  WRITE(1,*) '   texture{              '
  WRITE(1,*) '     pigment{color rgb<0,0,0>}'
  WRITE(1,*) '     finish{reflection <0.0,0.0,0.0> specular 0}        '
  WRITE(1,*) '          }                      '
  WRITE(1,*) ' scale 0.07'
  WRITE(1,*) '   rotate<0,0,0>           '
  WRITE(1,*) '   translate<',1.12*DCOS(alpha)-d(i,1)+x,',',1.12*DSIN(alpha)-d(i,2)+0.06,',',0.0,'> '
  WRITE(1,*) '}'  
END DO
! Making the y ticks
DO i=1,nty
  DO j=0,1000
    alpha=2.0D0*DACOS(-1.0D0)*DFLOAT(j)/DFLOAT(1000)
    beta=2.0D0*DACOS(-1.0D0)*DFLOAT(j+1)/DFLOAT(1000)
    WRITE(1,*) 'cylinder {<',(i*dy)*DCOS(alpha),',',(i*dy)*DSIN(alpha),',0>,'
    WRITE(1,*) '<',(i*dy)*DCOS(beta),',',(i*dy)*DSIN(beta),',0>,',0.002
    WRITE(1,*) '}'                  
  END DO
END DO
! DO i=-nty,nty
!   WRITE(1,*) 'cylinder {<',-side,',',i*dy,',0>,'
!   WRITE(1,*) '<',side,',',(i*dy),',0>,',0.001
!   WRITE(1,*) '}'
! END DO
WRITE(1,*) '  texture { pigment { color rgb<',0.0,',',0.0,',',0.0,'>} '
WRITE(1,*) '     finish{reflection <0.0,0.0,0.0> specular 0.3}        '
WRITE(1,*) '}'
WRITE(1,*) '}'

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Vertical bar for dataset 1
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Axis
WRITE(1,*) 'union {'
WRITE(1,*) 'cylinder {<',-side,',-1.1,0>,'
WRITE(1,*) '<',-side,',1.1,0>,',0.002
WRITE(1,*) '}'              
WRITE(1,*) 'cone {<',-side,',1.1,0>,',0.04
WRITE(1,*) '<',-side,',1.2,0>,',0.0
WRITE(1,*) '}'              
! Ticks
DO i=-nty,nty
  ! Tick itself
  WRITE(1,*) 'cylinder {<',-0.05-side,',',i*dy,',0>,'
  WRITE(1,*) '<',0.05-side,',',(i*dy),',0>,',0.002
  WRITE(1,*) '}'
  ! Label
  WRITE(string,'(I3)') NINT(ABS((i*dy)*ylim1))
  WRITE(1,*) 'text{'
  WRITE(1,*) '   ttf "arial.ttf",'
  WRITE(1,*) '   "'//(ADJUSTR(string))//'",1.0, 0'
  WRITE(1,*) ' scale 0.12'
  WRITE(1,*) '   rotate<0,0,0>           '
  WRITE(1,*) '   translate<',-side-0.27,',',i*dy-0.04,',',0.0,'> '
  WRITE(1,*) '}          '    
END DO
! Axis label
WRITE(1,*) 'text{'
WRITE(1,*) '   ttf "arial.ttf",'
WRITE(1,*) '   "Young'//"'"//'s Modulus (GPa.nm)",1.0, 0'
WRITE(1,*) ' scale 0.17'
WRITE(1,*) '   rotate<0,0,90>'
WRITE(1,*) '   translate<',-side-0.4,',',-1.00,',',0.0,'> '
WRITE(1,*) '}          '    
! Finishing
WRITE(1,*) '  texture { pigment { color rgb<',1.0,',',0.0,',',0.0,'>} '
WRITE(1,*) '     finish{reflection <0.8,0.0,0.0> specular 0.001}        '
WRITE(1,*) '}'
WRITE(1,*) '}'


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Plotting dataset 1
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
WRITE(1,*) 'union {'
DO i=1,n-1
    WRITE(1,*) 'cylinder {<',y1(i)*DCOS(theta(i)),',',y1(i)*DSIN(theta(i)),',0>,'
    WRITE(1,*) '<',y1(i+1)*DCOS(theta(i+1)),',',y1(i+1)*DSIN(theta(i+1)),',0>,',0.01
    WRITE(1,*) '}'                  
END DO
WRITE(1,*) '  texture { pigment { color rgb<',1.0,',',0.0,',',0.0,'>} '
WRITE(1,*) '     finish{reflection <0.4,0.0,0.0> specular 0.3}        '
WRITE(1,*) '}'
WRITE(1,*) '}'








!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Vertical bar for dataset 2
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Axis
WRITE(1,*) 'union {'
WRITE(1,*) 'cylinder {<',side,',-1.1,0>,'
WRITE(1,*) '<',side,',1.1,0>,',0.002
WRITE(1,*) '}'              
WRITE(1,*) 'cone {<',side,',1.1,0>,',0.04
WRITE(1,*) '<',side,',1.2,0>,',0.0
WRITE(1,*) '}'              
! Ticks
DO i=-nty,nty
  ! Tick itself
  WRITE(1,*) 'cylinder {<',-0.05+side,',',i*dy,',0>,'
  WRITE(1,*) '<',0.05+side,',',(i*dy),',0>,',0.002
  WRITE(1,*) '}'
  ! Label
  WRITE(string4,'(F4.2)') ABS((i*dy)*ylim2)
  WRITE(1,*) 'text{'
  WRITE(1,*) '   ttf "arial.ttf",'
  WRITE(1,*) '   "'//TRIM(ADJUSTL(string4))//'",1.0, 0'
  WRITE(1,*) ' scale 0.12'
  WRITE(1,*) '   rotate<0,0,0>           '
  WRITE(1,*) '   translate<',side+0.1,',',i*dy-0.04,',',0.0,'> '
  WRITE(1,*) '}          '  
END DO
! Axis label
WRITE(1,*) 'text{'
WRITE(1,*) '   ttf "arial.ttf",'
WRITE(1,*) '   "Poisson'//"'"//'s Ratio",1.0, 0'
WRITE(1,*) ' scale 0.17'
WRITE(1,*) '   rotate<0,0,-90>'
WRITE(1,*) '   translate<',side+0.45,',',0.55,',',0.0,'> '
WRITE(1,*) '}          '    
! Finishin
WRITE(1,*) '  texture { pigment { color rgb<',0.0,',',0.0,',',1.0,'>} '
WRITE(1,*) '     finish{reflection <0.0,0.0,0.8> specular 0.001}        '
WRITE(1,*) '}'
WRITE(1,*) '}'
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Plotting dataset 2
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
WRITE(1,*) 'union {'
DO i=1,n-1
    WRITE(1,*) 'cylinder {<',y2(i)*DCOS(theta(i)),',',y2(i)*DSIN(theta(i)),',0>,'
    WRITE(1,*) '<',y2(i+1)*DCOS(theta(i+1)),',',y2(i+1)*DSIN(theta(i+1)),',0>,',0.01
    WRITE(1,*) '}'                  
END DO
WRITE(1,*) '  texture { pigment { color rgb<',0.0,',',0.0,',',1.0,'>} '
WRITE(1,*) '     finish{reflection <0.0,0.0,0.4> specular 0.3}        '
WRITE(1,*) '}'
WRITE(1,*) '}'



!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Rendering POV
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
CLOSE(UNIT=1)
CALL SYSTEM(pov_command//' polar-plot.pov')       !!!

END PROGRAM ribbon

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
