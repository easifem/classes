!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate the gnuplot options
!
! Deallocate has an empty body today. The test checks that it can be
! called on a set object and that the object can still be used.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate can be called and the object reused
BLOCK
  CALL obj%SetOptions(String("set grid"))
  CALL obj%DEALLOCATE()
  CALL obj%SetOptions(String("set key left"))
  CALL OK(obj%options(1)%chars() .EQ. "set key left", &
          "Deallocate: object reused")
END BLOCK

END PROGRAM main
