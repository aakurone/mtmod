!----------------------------------------------------------------------!
!                                                                      !
! Example main program for mtmod: Mersenne Twisters RNG                !
! Make and print out a histogram of exp(r), r is uniform RN in [0,1).  !
! Compilation: gfortran mtfort90.f90 mtmod_exp.f90                     !
!                                                                      !
!     A. Kuronen, 2022                                                 !
!                                                                      !
!----------------------------------------------------------------------!

program mtmod_exp

  use mtdefs, only : rk
  use mtmod
  implicit none

  integer :: seed              ! Seed for RNG
  integer :: irn_low,irn_high  ! Integer RN limits
  integer,parameter :: offset=2,nmax=1000
  integer :: i,irn,imax
  integer,allocatable :: hist(:)
  real(rk) :: rn,scale=270.0
  character(len=100) :: arg,fmt='(g12.4,5x,g12.4,5x,i12)'

  if (command_argument_count()/=2) then
     call get_command_argument(0,arg)
     write(0,'(a)') 'usage: '//trim(arg)//' imax seed'
     write(0,'(a)') 'if seed<=0 -> get seed from /dev/random'
     stop
  end if

  call get_command_argument(1,arg); read(arg,*) imax
  call get_command_argument(2,arg); read(arg,*) seed
  if (seed<=0) then
     seed=getseed(info=1,file=1)
  end if
  call sgrnd(seed)

  ! On purpose allocate one element below and above limits.
  ! In the end they should be zero.
  allocate(hist(0:nmax))
  hist=0
  
  do i=1,imax
     rn=grnd()
     irn=nint(scale*exp(rn))
     hist(irn)=hist(irn)+1
  end do

  do i=0,nmax
     print '(i0,2x,i0)',i,hist(i)
  end do
  
end program mtmod_exp
