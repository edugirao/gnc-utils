PROGRAM bands2dat
! Version 1.2 - 08.10.2025
IMPLICIT NONE
INTEGER:: nk,nspin,nband,ik,is,ib,i
REAL(kind=8),ALLOCATABLE:: e(:,:,:),k(:)
REAL(kind=8):: ef,kmin,kmax,emin,emax
LOGICAL:: fermi,crystal
CHARACTER*2:: arg1,arg2      

fermi=.false.
crystal=.true.
CALL get_command_argument(1,arg1)
CALL get_command_argument(2,arg2)
IF(LEN_TRIM(arg1).ne.0)THEN
  IF(TRIM(arg1).eq.'-f') fermi=.true.
END IF
IF(LEN_TRIM(arg2).ne.0)THEN
  IF(TRIM(arg2).eq.'-f') fermi=.true.
END IF
IF(LEN_TRIM(arg1).ne.0)THEN
  IF(TRIM(arg1).eq.'-m') crystal=.false.
END IF
IF(LEN_TRIM(arg2).ne.0)THEN
  IF(TRIM(arg2).eq.'-m') crystal=.false.
END IF

read(5,*) ef
IF(crystal)THEN
  read(5,*) kmin, kmax
  read(5,*) emin, emax
END IF
read(5,*) nband, nspin, nk
IF(.not.crystal) nk=2
ALLOCATE(e(nband,nspin,nk),k(nk))
IF(.not.crystal) nk=1
write(6,"(a)") '# --------------------------------------------------------------------------'
write(6,"(a,f10.4)")  '# E_F               = ', ef
write(6,"(a,2f10.4)") '# k_min, k_max      = ', kmin, kmax
write(6,"(a,2f10.4)") '# E_min, E_max      = ', emin, emax
write(6,"(a,3i6)")    '# Nbands, Nspin, Nk = ', nband, nspin, nk
write(6,"(a)") '#'
write(6,"(a)") '#        k            E'
write(6,"(a)") '# --------------------------------------------------------------------------'
IF(.not.crystal)THEN
  READ(5,*) (i,((e(ib,is,ik),ib=1,nband), is=1,nspin), ik=1,nk)
  e(:,:,2)=e(:,:,1)
  nk=2
  k(1)=1.0
  k(2)=2.0
ELSE IF(crystal)THEN
  READ(5,*) (k(ik),((e(ib,is,ik),ib=1,nband), is=1,nspin), ik=1,nk)
END IF

IF(.not.fermi) ef=0.0D0
do is = 1, nspin
  do ib = 1, nband
     write(6,"(2f14.6)") ( k(ik), e(ib,is,ik)-ef, ik = 1, nk)
     write(6,"(/)")
  enddo
enddo
STOP
END PROGRAM bands2dat
