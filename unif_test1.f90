!----------------------------------------------------------------------!
!                                                                      !
! Test good old unif() for returning ones.                             !
!                                                                      !
!     A. Kuronen, 2022                                                 !
!                                                                      !
!----------------------------------------------------------------------!

program unif_test1
  use mtdefs, only : rk
  use mtmod, only : getseed
  implicit none
  integer,parameter :: MAXBUF=80,ik=selected_int_kind(12) ! argument 12 gives 8 byte ints
  real(rk) :: x,rn,t1,t2
  integer(ik) :: seed
  character(MAXBUF) :: arg,ofile='unif_test.dat',fmt='(i0,x,i0,5x,g20.10,10x,g20.10)'
  integer(ik) :: nmax,n,nones=0

  seed=getseed(info=1)
  call get_command_argument(1,arg)
  read(arg,*) nmax
  call cpu_time(t1)
  do n=1,nmax
     rn=unif(seed)
     if (rn>=1.0_rk) then
        nones=nones+1
     end if
  end do
  call cpu_time(t2)

  print fmt,nones,nmax,real(nones,rk)/real(nmax,rk),t2-t1
  open(1,file=ofile,position='append',recl=132)
  write(1,fmt) nones,nmax,real(nones,rk)/real(nmax,rk),t2-t1
  close(1)

contains
  !---------------------------------------------------------------------
  function unif(ix)
    implicit none
    real(rk) :: unif
    integer(ik),intent(inout) :: ix
    integer(ik) :: k1
    real(rk),parameter :: p=4.656612875d-10
    integer(ik),parameter ::  ii=127773,jj=2147483647
    integer(ik),parameter :: i1=16807,i2=2836
    k1 = ix/ii
    ix = i1*( ix - k1*ii) - k1 * i2
    if ( ix .lt. 0) ix = ix + jj
    unif = ix * p
    return
  end function unif
  !---------------------------------------------------------------------
  
  
end program unif_test1
