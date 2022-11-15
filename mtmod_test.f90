!----------------------------------------------------------------------!
!                                                                      !
! Example main program for mtmod: Mersenne Twisters RNG                !
! Compilation: gfortran mtfort90.f90 mtmod_test.f90                    !
!                                                                      !
!     A. Kuronen, 2022                                                 !
!                                                                      !
!----------------------------------------------------------------------!

program mtmod_test

  use mtdefs, only : rk
  use mtmod
  implicit none

  real(rk) :: rrn                    ! Real uniformly distributed RN
  real(rk) :: grn                    ! Real Gaussian RN
  integer :: irn                     ! Integer uniformly distributed RN
  integer :: seed                    ! Seed number, either from user or /dev/random
  integer :: irn_low=1,irn_high=100  ! Integer RN limits
  integer :: n,nmax
  character(len=100) :: arg,fmt='(g12.4,5x,g12.4,5x,i12)'

  if (command_argument_count()/=2) then
     call get_command_argument(0,arg)
     write(0,'(a)') 'usage: '//trim(arg)//' nmax seed'
     write(0,'(a)') 'if seed<=0 -> get seed from /dev/random'
     stop
  end if

  call get_command_argument(1,arg); read(arg,*) nmax
  call get_command_argument(2,arg); read(arg,*) seed
  if (seed<=0) then
     seed=getseed(info=1,file=1)
  end if
  call sgrnd(seed)
  
  do n=1,nmax
     rrn=grnd()
     grn=gaussrnd()
     irn=igrnd(irn_low,irn_high)
     print fmt,rrn,grn,irn
  end do
  
end program mtmod_test
