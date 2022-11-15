!----------------------------------------------------------------------!
!                                                                      !
! Example main program for mtmod: Mersenne Twisters RNG                !
! Make and print out a histogram of integer RNs.                       !
! Compilation: gfortran mtfort90.f90 mtmod_hist.f90                    !
!                                                                      !
!     A. Kuronen, 2022                                                 !
!                                                                      !
!----------------------------------------------------------------------!

program mtmod_hist

  use mtdefs, only : rk
  use mtmod
  implicit none

  integer :: seed              ! Seed for RNG
  integer :: irn_low,irn_high  ! Integer RN limits
  integer :: nmax              ! Number of samples
  integer,parameter :: offset=2
  integer :: irn,n
  integer,allocatable :: hist(:)
  character(len=100) :: arg,fmt='(g12.4,5x,g12.4,5x,i12)'

  if (command_argument_count()/=4) then
     call get_command_argument(0,arg)
     write(0,'(a)') 'usage: '//trim(arg)//' nmax seed irn_low irn_high'
     write(0,'(a)') 'if seed<=0 -> get seed from /dev/random'
     stop
  end if

  call get_command_argument(1,arg); read(arg,*) nmax
  call get_command_argument(2,arg); read(arg,*) seed
  call get_command_argument(3,arg); read(arg,*) irn_low
  call get_command_argument(4,arg); read(arg,*) irn_high
  if (seed<=0) then
     seed=getseed(info=1,file=1)
  end if
  call sgrnd(seed)

  ! On purpose allocate one element below and above limits.
  ! In the end they should be zero.
  allocate(hist(irn_low-offset:irn_high+offset))
  hist=0
  
  do n=1,nmax
     irn=igrnd(irn_low,irn_high)
     hist(irn)=hist(irn)+1
  end do

  do n=irn_low-offset,irn_high+offset
     print '(i0,2x,i0)',n,hist(n)
  end do
  
end program mtmod_hist
