
program test_const
  use, intrinsic :: iso_fortran_env
  implicit none  
  integer, parameter :: r8 = real64
  integer, parameter :: i8 = int64
  character(len=80) :: fmt='(a,t16,g50.40)',fmtb='(b64.64)',fmt2='(a,t20,a)'
  real(r8),    parameter :: pi253_1  = 1._r8/(2._r8**53 - 1._r8)
  real(r8),    parameter :: pi253    = 1._r8/(2._r8**53)
  real(r8),    parameter :: pi252    = 1._r8/(2._r8**52)
  integer(i8), parameter :: matrix_a = -5403634167711393303_i8

  print *
  print fmt,'pi253_1',pi253_1
  print fmt,'pi253',pi253
  print fmt,'pi252',pi252
  print fmt,'eps',epsilon(pi252)
  print *
  print fmt2,'pi253_1',trim(flbits(pi253_1))
  print fmt2,'pi253_1',trim(flbits(pi253))
  print fmt2,'pi252',trim(flbits(pi252))
  print fmt2,'epsilon(pi252)',trim(flbits(epsilon(pi252)))
  print *
  print fmt,'1+pi253',1.0_r8+pi253
  print fmt,'1+2*pi252',1.0_r8+2.0_r8*pi252
  print fmt,'1+eps',1.0_r8+epsilon(pi252)
  print fmt,'1+eps/2',1.0_r8+epsilon(pi252)/2.0_r8
  print *
  print '(a,b64.64)','matrix_a ',matrix_a
  print *

contains

  character(len=80) function flbits(x)
    implicit none
    real(r8),intent(in) :: x
    character(len=80) :: c
    write(c,'(b64.64)') x
    flbits=c(1:1)//' | '//c(2:12)//' | '//c(13:)
  end function flbits
  
end program test_const
  
