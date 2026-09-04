PROGRAM graphyne_maker
IMPLICIT NONE

INTEGER:: nat,i,j,l,m,nat_frame,lx,ly
REAL(KIND=8):: a(3,3),r1(3),r2(3),r3(3),r4(3)
REAL(KIND=8),ALLOCATABLE:: r(:,:),p(:,:)
CHARACTER*1,ALLOCATABLE:: atom(:),aa(:)
CHARACTER*100:: filelabel
LOGICAL,ALLOCATABLE:: frame(:)

lx=50.0
ly=50.0
WRITE(*,*) 'Enter the filelabel'
READ(*,*) filelabel
OPEN(UNIT=1,FILE=TRIM(ADJUSTL(filelabel))//'.xyz')
READ(1,*) nat
READ(1,*)
ALLOCATE(p(nat,3),atom(nat))
DO i=1,nat
  READ(1,*) atom(i),p(i,:)
END DO
CLOSE(UNIT=1)

OPEN(UNIT=1,FILE=TRIM(ADJUSTL(filelabel))//'.lat')
READ(1,*) a(1,:)
READ(1,*) a(2,:)
! READ(1,*) a(3,:)
CLOSE(UNIT=1)


ALLOCATE(r(nat*25*25,3),frame(nat*25*25),aa(nat*25*25))
nat_frame=0
frame=.false.
m=0
DO j=-12,12
DO l=-12,12
DO i=1,nat
  m=m+1
  r(m,:)=p(i,:)+j*a(1,:)+l*a(2,:)
  aa(m)=atom(i)
  IF((ABS(r(m,1)).le.lx/2.0).AND.(ABS(r(m,2)).le.ly/2.0))THEN
    nat_frame=nat_frame+1
    frame(m)=.true.
  END IF
END DO
END DO
END DO

OPEN(UNIT=1,FILE=TRIM(ADJUSTL(filelabel))//'-frame.xyz')
WRITE(1,*) nat_frame
WRITE(1,*) 
DO i=1,nat*25*25
  IF(frame(i))THEN
    WRITE(1,*) aa(i),r(i,:)
  END IF
END DO
WRITE(1,*) 
CLOSE(UNIT=1)

! OPEN(UNIT=1,FILE=TRIM(ADJUSTL(filelabel))//'-replicated.xyz')
! WRITE(1,*) nat*25*25
! WRITE(1,*) 
! DO i=1,nat*25*25
!   WRITE(1,*) 'C',r(i,:)
! END DO
! WRITE(1,*) 
! CLOSE(UNIT=1)




OPEN(UNIT=1,FILE=TRIM(ADJUSTL(filelabel))//'-frame.tcl')
write(1,*) 'graphics top color ',16
DO i=1,nat*25*25
  IF(frame(i))THEN
    IF(aa(i).eq.'C') write(1,*) 'graphics top color ',16
    IF(aa(i).eq.'C') WRITE(1,*) 'graphics top sphere {',r(i,:),'} radius ',0.4,' resolution 70'
    IF(aa(i).eq.'H') write(1,*) 'graphics top color ',8    
    IF(aa(i).eq.'H') WRITE(1,*) 'graphics top sphere {',r(i,:),'} radius ',0.25,' resolution 70'    
  END IF
END DO
DO i=1,nat*25*25
DO j=i+1,nat*25*25
  IF(DSQRT(SUM((r(i,:)-r(j,:))**2)).gt.1.70D0) CYCLE
  IF(frame(i).AND.frame(j))THEN
    IF((aa(i).eq.'C').AND.(aa(j).eq.'H')) WRITE(1,*) 'graphics top color ',16
    IF((aa(i).eq.'C').AND.(aa(j).eq.'H')) WRITE(1,*) &
    & 'graphics top cylinder {',r(i,:),'} {',(r(i,:)+r(j,:))/2,'} radius ',0.1,' resolution 70 filled yes'
    IF((aa(i).eq.'C').AND.(aa(j).eq.'H')) WRITE(1,*) 'graphics top color ',8    
    IF((aa(i).eq.'C').AND.(aa(j).eq.'H')) WRITE(1,*) &
    & 'graphics top cylinder {',r(j,:),'} {',(r(i,:)+r(j,:))/2,'} radius ',0.1,' resolution 70 filled yes'
    IF((aa(j).eq.'C').AND.(aa(i).eq.'H')) WRITE(1,*) 'graphics top color ',8
    IF((aa(j).eq.'C').AND.(aa(i).eq.'H')) WRITE(1,*) &
    & 'graphics top cylinder {',r(i,:),'} {',(r(i,:)+r(j,:))/2,'} radius ',0.1,' resolution 70 filled yes'
    IF((aa(j).eq.'C').AND.(aa(i).eq.'H')) WRITE(1,*) 'graphics top color ',16    
    IF((aa(j).eq.'C').AND.(aa(i).eq.'H')) WRITE(1,*) &
    & 'graphics top cylinder {',r(j,:),'} {',(r(i,:)+r(j,:))/2,'} radius ',0.1,' resolution 70 filled yes'    
    
    
    IF((aa(i).eq.'C').AND.(aa(j).eq.'C')) WRITE(1,*) 'graphics top color ',16
    IF((aa(i).eq.'C').AND.(aa(j).eq.'C')) WRITE(1,*) &
    & 'graphics top cylinder {',r(i,:),'} {',r(j,:),'} radius ',0.15,' resolution 70 filled yes'
   
    
  END IF
  
  
  IF((frame(i)).AND.(.not.frame(j)))THEN
    DO l=1,1000
      r1=r(i,:)+(r(j,:)-r(i,:))*l/1000.0
      IF((ABS(r1(1)).gt.lx/2.0).OR.(ABS(r1(2)).gt.ly/2.0))THEN
        r1=r(i,:)+(r(j,:)-r(i,:))*(l-1)/1000.0
        EXIT
      END IF
    END DO
    WRITE(1,*) 'graphics top cylinder {',r(i,:),'} {',r1,'} radius ',0.15,' resolution 70 filled yes'
  END IF  

  
  IF((frame(j)).AND.(.not.frame(i)))THEN
    DO l=1,1000
      r1=r(j,:)+(r(i,:)-r(j,:))*l/1000.0
      IF((ABS(r1(1)).gt.lx/2.0).OR.(ABS(r1(2)).gt.ly/2.0))THEN
        r1=r(j,:)+(r(i,:)-r(j,:))*(l-1)/1000.0
        EXIT
      END IF
    END DO
    WRITE(1,*) 'graphics top cylinder {',r(j,:),'} {',r1,'} radius ',0.15,' resolution 70 filled yes'
  END IF    
  
  
END DO
END DO

write(1,*) 'graphics top color ',1
r1=0.0D0
r1(1)=lx/2.0
r1(2)=ly/2.0
r2=0.0D0
r2(1)=-lx/2.0
r2(2)=ly/2.0
r3=0.0D0
r3(1)=-lx/2.0
r3(2)=-ly/2.0
r4=0.0D0
r4(1)=lx/2.0
r4(2)=-ly/2.0
WRITE(1,*) 'graphics top sphere {',r1,'} radius ',0.41,' resolution 70'
WRITE(1,*) 'graphics top sphere {',r2,'} radius ',0.41,' resolution 70'
WRITE(1,*) 'graphics top sphere {',r3,'} radius ',0.41,' resolution 70'
WRITE(1,*) 'graphics top sphere {',r4,'} radius ',0.41,' resolution 70'
WRITE(1,*) 'graphics top cylinder {',r1,'} {',r2,'} radius ',0.41,' resolution 70 filled yes'
WRITE(1,*) 'graphics top cylinder {',r2,'} {',r3,'} radius ',0.41,' resolution 70 filled yes'
WRITE(1,*) 'graphics top cylinder {',r3,'} {',r4,'} radius ',0.41,' resolution 70 filled yes'
WRITE(1,*) 'graphics top cylinder {',r4,'} {',r1,'} radius ',0.41,' resolution 70 filled yes'
WRITE(1,*) 
CLOSE(UNIT=1)




END PROGRAM graphyne_maker
