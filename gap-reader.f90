PROGRAM gap_reader

IMPLICIT none
INTEGER:: nb,ns,nk,i,j,k
DOUBLE PRECISION:: ef,cbm,vbm
DOUBLE PRECISION,ALLOCATABLE:: kv(:),e(:,:,:)
LOGICAL:: fermi
CHARACTER*2:: arg      

fermi=.false.
CALL get_command_argument(1,arg)
IF(LEN_TRIM(arg).ne.0)THEN
  IF(TRIM(arg).eq.'-f') fermi=.true.
END IF

READ(5,*)
READ(5,'(21X,F11.4)') ef
READ(5,*)
READ(5,*)
READ(5,'(21X,I7,I6,I6)') nb,ns,nk
READ(5,*)
READ(5,*)
READ(5,*)
IF(fermi) ef=0.0D0
ALLOCATE(kv(nk),e(ns,nb,nk))
! DO i=1,ns
! DO j=1,nb
! DO k=1,nk
!   READ(5,*) kv(k),e(i,j,k)
! END DO
! END DO
! END DO
READ(5,*) (((kv(k),e(i,j,k),k=1,nk),j=1,nb),i=1,ns)


 cbm= 10000
 vbm=-10000
DO i=1,ns
DO j=1,nb
DO k=1,nk
  IF(e(i,j,k).lt.ef)THEN
    IF(e(i,j,k).gt.vbm) vbm=e(i,j,k)
  ELSE
    IF(e(i,j,k).lt.cbm) cbm=e(i,j,k)
  END IF
END DO
END DO
END DO
print*,cbm-vbm



END PROGRAM gap_reader
