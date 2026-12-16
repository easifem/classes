!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Multiply 3D monomials with different variable names
!
! Both factors must use the same variable names in the same order. A
! debug build raises an error if they differ. SetStopOnError(.FALSE.)
! lets the program go on, so the test can count the errors.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

TYPE(Monomial3D_) :: f
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

f = Monomial3D(n1=1, n2=0, n3=0, varname1="x", varname2="y", &
               varname3="z")

! Test 1: the same names in the same order give no error
BLOCK
  TYPE(Monomial3D_) :: g, h
  g = Monomial3D(n1=0, n2=1, n3=0, varname1="x", varname2="y", &
                 varname3="z")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  h = f * g
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "same names")
  CALL OK(ALL(h%GetDegree() .EQ. [1, 1, 0]), "f*g = x y")
END BLOCK

! Test 2: the same names in another order
BLOCK
  TYPE(Monomial3D_) :: g, h
  g = Monomial3D(n1=1, n2=0, n3=0, varname1="y", varname2="x", &
                 varname3="z")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  h = f * g
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + expectedErrors, &
          "names in another order")
END BLOCK

! Test 3: only the third name is different
BLOCK
  TYPE(Monomial3D_) :: g, h
  g = Monomial3D(n1=1, n2=0, n3=0, varname1="x", varname2="y", &
                 varname3="t")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  h = f * g
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + expectedErrors, &
          "third name is different")
END BLOCK

CALL e%SetStopOnError(math%yes)

END PROGRAM main
