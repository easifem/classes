!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Signs in the readable string of a 1D polynomial
!
! The string of GetDisplayString does not start with a plus sign. A plus
! sign only separates a positive term from the term before it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Polynomial1D_) :: p
TYPE(String) :: astr
CHARACTER(:), ALLOCATABLE :: s

CALL e%SetQuietMode(math%yes)

! Test 1: p = 1 + 3x^2 has a plus sign between the terms only
BLOCK
  p = Polynomial1D(coeff=[1.0_DFP, 3.0_DFP], degree=[0_I4B, 2_I4B], &
                   varname="x")
  astr = p%GetDisplayString()
  s = astr%chars()
  CALL OK(INDEX(s, "+") .NE. 1, "1 + 3x^2: no plus sign at the start")
  CALL OK(INDEX(s, "x^0+") .GT. 0, "1 + 3x^2: plus sign after x^0")
END BLOCK

! Test 2: the first visible term of 0 + 3x^2 gets no plus sign
BLOCK
  p = Polynomial1D(coeff=[0.0_DFP, 3.0_DFP], degree=[0_I4B, 2_I4B], &
                   varname="x")
  astr = p%GetDisplayString()
  s = astr%chars()
  CALL OK(INDEX(s, "+") .NE. 1, "0 + 3x^2: no plus sign at the start")
  CALL OK(INDEX(s, "x^2") .GT. 0, "0 + 3x^2: has the term x^2")
END BLOCK

! Test 3: p = -1 - 3x^2 keeps the minus signs
BLOCK
  p = Polynomial1D(coeff=[-1.0_DFP, -3.0_DFP], degree=[0_I4B, 2_I4B], &
                   varname="x")
  astr = p%GetDisplayString()
  s = astr%chars()
  CALL OK(INDEX(s, "-") .EQ. 1, "-1 - 3x^2: starts with a minus sign")
  CALL OK(INDEX(s, "x^0-") .GT. 0, "-1 - 3x^2: minus sign after x^0")
END BLOCK

CALL p%DEALLOCATE()
IF (ALLOCATED(s)) DEALLOCATE (s)

END PROGRAM main
