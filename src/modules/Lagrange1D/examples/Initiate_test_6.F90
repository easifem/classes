!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate of a 1D Lagrange space checks the number of points
!
! obj%Initiate(x, order, varname) of LagrangeSpace1D_ needs order + 1
! points. A debug build raises an error for any other number of points.
! SetStopOnError(.FALSE.) lets the program go on, so the test can count
! the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LagrangeSpace1D_Class, ONLY: LagrangeSpace1D
USE LagrangeSpace1D_Class, ONLY: LagrangeSpace1D_
USE LagrangeSpace1D_Class, ONLY: LagrangeSpace1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 0.5_DFP, 1.0_DFP]
TYPE(LagrangeSpace1D_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: three points and order 2 raise no error
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(x=x, order=2_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "right order: no error")
END BLOCK

! Test 2: too many points for the order
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(x=x, order=1_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "too many points: one error")
END BLOCK

! Test 3: too few points for the order
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(x=x, order=3_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "too few points: one error")
END BLOCK

! Test 4: the function LagrangeSpace1D has the same check
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj = LagrangeSpace1D(x=x, order=1_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "LagrangeSpace1D: one error")
END BLOCK

! Test 5: the function LagrangeSpace1D_Pointer has the same check
BLOCK
  CLASS(LagrangeSpace1D_), POINTER :: ptr

  nerr = e%GetCounter(EXCEPTION_ERROR)
  ptr => LagrangeSpace1D_Pointer(x=x, order=1_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "LagrangeSpace1D_Pointer: one error")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

END PROGRAM main
