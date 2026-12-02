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
CLOSE(UNIT=1)


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! POV header
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
OPEN(UNIT=2,FILE='polar-plot.svg')
write(2,*) '<svg viewBox="-1.944 -1.150 3.845 2.297">'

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
  IF((i-1)*360/ntx.eq.120) d(i,1)=0.17
  IF((i-1)*360/ntx.eq.120) d(i,2)=0.043    
  IF((i-1)*360/ntx.eq.150) d(i,1)=0.2
  IF((i-1)*360/ntx.eq.150) d(i,2)=0.03
  IF((i-1)*360/ntx.eq.180) d(i,1)=0.19
  IF((i-1)*360/ntx.eq.180) d(i,2)=0.043
  IF((i-1)*360/ntx.eq.210) d(i,1)=0.17
  IF((i-1)*360/ntx.eq.210) d(i,2)=0.045
  IF((i-1)*360/ntx.eq.240) d(i,1)=0.16
  IF((i-1)*360/ntx.eq.240) d(i,2)=0.03  
  IF((i-1)*360/ntx.eq.270) d(i,1)=0.1
  IF((i-1)*360/ntx.eq.270) d(i,2)=0.022    
  IF((i-1)*360/ntx.eq.300) d(i,1)=0.05
  IF((i-1)*360/ntx.eq.300) d(i,2)=0.015    
  IF((i-1)*360/ntx.eq.330) d(i,1)=0.074
  IF((i-1)*360/ntx.eq.330) d(i,2)=0.03  
END DO
! Making the x ticks
DO i=1,ntx
  ! x tick
  alpha=2.0D0*pi*DFLOAT(i-1)/DFLOAT(ntx)
  write(2,*) '<line x1="0" y1="0" x2="',DCOS(alpha),'" y2="',DSIN(alpha),'" style="stroke:black;stroke-width:0.005" />'  
  ! angle label
  WRITE(string,'(I3)') (i-1)*360/ntx  
  write(2,*) '<text x="',1.12*DCOS(alpha)-d(i,1)-0.0105, &
               & '" y="',1.12*DSIN(alpha)-d(i,2)+0.1,'" fill="black"', &
               & ' font-family="Arial" font-size="0.15" >',TRIM(ADJUSTL(string)),'</text>'
  ! Degree symbol
  x=0.2
  IF((i-1)*360/ntx.lt.100) x=0.117
  IF((i-1)*360/ntx.lt.10) x=0.04
  write(2,*) '<text x="',1.12*DCOS(alpha)-d(i,1)+0.043+x, &
               & '" y="',1.12*DSIN(alpha)-d(i,2)+0.04,'" fill="black"', &
               & ' font-family="Arial" font-size="0.0875" > o </text>'  
END DO

! Making the y ticks
DO i=1,nty
  DO j=0,1000
    alpha=2.0D0*DACOS(-1.0D0)*DFLOAT(j)/DFLOAT(1000)
    beta=2.0D0*DACOS(-1.0D0)*DFLOAT(j+1)/DFLOAT(1000)
    write(2,*) '<circle cx="0" cy="0" r="',(i*dy),'" stroke="black" stroke-width="0.005"', &
  & ' fill="none" />'
  END DO
END DO

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Vertical bar for dataset 1
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Axis
write(2,*) '<line x1="-1.4" y1="-1.1" x2="-1.4" y2="1.1" style="stroke:black;stroke-width:0.01" />'
write(2,*) '<polygon points="-1.45,-1.05 -1.35,-1.05 -1.4,-1.15" style="fill:black;stroke:black;stroke-width:0.0001" />'
! Ticks
DO i=-nty,nty
  ! Tick itself
  write(2,*) '<line x1="-1.45" y1="',i*dy,'" x2="-1.35" y2="',i*dy,'" style="stroke:black;stroke-width:0.01" />'
  ! Label
  WRITE(string,'(I3)') NINT(ABS((i*dy)*ylim1))
  x=0.0D0
  IF(NINT(ABS((i*dy)*ylim1)).lt.100) x=0.055
  IF(NINT(ABS((i*dy)*ylim1)).lt.10) x=0.110
  write(2,*) '<text x="',-1.73+x,'" y="',i*dy+0.055,'" fill="black"', &
               & ' font-family="Arial" font-size="0.15" >',TRIM(ADJUSTL(string)),'</text>' 
END DO
! 1.2 20x
! Axis label
write(2,*) '<text x="',-1.0,'" y="',-1.82,'" transform="rotate(-90)" fill="black"', &
               & ' font-family="Arial" font-size="0.17" >Young'//"'"//'s Modulus (GPa.nm)</text>' 

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Plotting dataset 1
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
write(2,*) '<polyline points="'
DO i=1,n-1
  write(2,*) y1(i)*DCOS(theta(i)),',',y1(i)*DSIN(theta(i))
END DO
write(2,*) '" style="stroke:red;stroke-width:0.02" fill="none" />'



!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Vertical bar for dataset 2
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Axis
write(2,*) '<line x1="1.3" y1="-1.1" x2="1.3" y2="1.1" style="stroke:black;stroke-width:0.01" />'
write(2,*) '<polygon points="1.35,-1.05 1.25,-1.05 1.3,-1.15" style="fill:black;stroke:black;stroke-width:0.0001" />'
! Ticks
DO i=-nty,nty
  ! Tick itself
  write(2,*) '<line x1="1.25" y1="',i*dy,'" x2="1.35" y2="',i*dy,'" style="stroke:black;stroke-width:0.01" />'  
  ! Label
  WRITE(string4,'(F4.2)') ABS((i*dy)*ylim2)  
  write(2,*) '<text x="1.4" y="',i*dy+0.055,'" fill="black"', &
               & ' font-family="Arial" font-size="0.15" >',TRIM(ADJUSTL(string4)),'</text>'   
END DO
! Axis label
write(2,*) '<text x="',-0.55,'" y="',-1.78,'" transform="rotate(90)" fill="black"', &
               & ' font-family="Arial" font-size="0.17" >Poisson'//"'"//'s Ratio</text>' 
               
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Plotting dataset 2
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
write(2,*) '<polyline points="'
DO i=1,n-1
  write(2,*) y2(i)*DCOS(theta(i)),',',y2(i)*DSIN(theta(i))
END DO
write(2,*) '" style="stroke:blue;stroke-width:0.02" fill="none" />'
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Rendering POV
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

write(2,*) ' </svg>'
CLOSE(UNIT=2)
END PROGRAM ribbon

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
