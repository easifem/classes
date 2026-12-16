!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Product of 2D monomials with different variable names
!
! Both factors of obj1 * obj2 must have the same variable names. The
! tests check, in a debug build, that the product raises one error when
! the names differ and no error when they agree. The test turns off
! stop-on-error, so the program goes on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial2D_) :: f, h
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL f%Initiate(n1=1, n2=0, varname1="x", varname2="y")

! Test 1: no error when the names agree
BLOCK
  TYPE(Monomial2D_) :: g
  CALL g%Initiate(n1=2, n2=1, varname1="x", varname2="y")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  h = f * g
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "same names: no error")
  CALL OK(ALL(h%GetDegree() .EQ. [3, 1]), "same names: degree")
END BLOCK

! Test 2: an error when both names differ
BLOCK
  TYPE(Monomial2D_) :: g
  CALL g%Initiate(n1=1, n2=0, varname1="s", varname2="t")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  h = f * g
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "both names differ: one error")
END BLOCK

! Test 3: an error when only the second name differs
BLOCK
  TYPE(Monomial2D_) :: g
  CALL g%Initiate(n1=1, n2=0, varname1="x", varname2="t")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  h = f * g
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "second name differs: one error")
END BLOCK

! Test 4: the product still works on arrays
BLOCK
  TYPE(Monomial2D_) :: g(2), r(2)
  CALL g(1)%Initiate(n1=0, n2=1, varname1="x", varname2="y")
  CALL g(2)%Initiate(n1=2, n2=2, varname1="x", varname2="y")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  r(1:2) = f * g
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "array: no error")
  CALL OK(ALL(r(1)%GetDegree() .EQ. [1, 1]), "array: degree of r(1)")
  CALL OK(ALL(r(2)%GetDegree() .EQ. [3, 2]), "array: degree of r(2)")
END BLOCK

CALL e%SetStopOnError(math%yes)

END PROGRAM main
