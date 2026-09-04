      PROGRAM eig_reader
      IMPLICIT none      
      INTEGER :: ne,nk,ns,i,j,l,s
      REAL(KIND=8), ALLOCATABLE :: energy(:,:,:)
      REAL(KIND=8):: ef,cbm,vbm
      LOGICAL:: fermi
      CHARACTER*2:: arg            

fermi=.false.
CALL get_command_argument(1,arg)
IF(LEN_TRIM(arg).ne.0)THEN
  IF(TRIM(arg).eq.'-f') fermi=.true.
END IF      
      
      ! Reading data
      READ(5,*) ef
      READ(5,*) ne,ns,nk
      ALLOCATE(energy(ns,nk,ne))
      READ(5,*) (j,((energy(s,i,l),l=1,ne),s=1,ns),i=1,nk)

      vbm=-1000.0
      cbm=1000.0
      do i=1,ns
        do j=1,nk
          do l=1,ne
           IF((energy(i,j,l).lt.ef).AND.(energy(i,j,l).gt.vbm)) vbm=energy(i,j,l)
           IF((energy(i,j,l).gt.ef).AND.(energy(i,j,l).lt.cbm)) cbm=energy(i,j,l)
          enddo
        enddo
      enddo     
!       ef=(cbm+vbm)*0.5D0
      IF(fermi) energy=energy-ef
      IF(fermi) ef=0.0D0            
      DO s=1,ns
        DO i=1,ne
          WRITE(6,*) 0.0,energy(s,1,i)
          WRITE(6,*) 1.0,energy(s,1,i)
          WRITE(6,*)
        END DO
      END DO
      WRITE(6,*) 0.0,ef
      WRITE(6,*) 1.0,ef
      
      END PROGRAM eig_reader


