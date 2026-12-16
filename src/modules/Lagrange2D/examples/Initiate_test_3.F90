!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate of LagrangeSpace2D_ checks the number of points
!
! The number of points in x must match order and elemType. The debug
! build raises an error if it does not. SetStopOnError(.FALSE.) lets the
! program go on, so the test can count the errors.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE LagrangeSpace2D_Class, ONLY: LagrangeSpace2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: x(2, 4)
TYPE(LagrangeSpace2D_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

x = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
             1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])

! Test 1: four points do not fit a triangle of order 1
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    elemType=Triangle)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "4 points, triangle: one error")
END BLOCK

! Test 2: four points do not fit a quadrangle of order 2
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(x=x, order=2_I4B, varname1="x", varname2="y", &
                    elemType=Quadrangle)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "4 points, quadrangle of order 2: one error")
END BLOCK

! Test 3: four points fit a quadrangle of order 1
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    elemType=Quadrangle)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "4 points, quadrangle of order 1: no error")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL obj%Deallocate()
END PROGRAM main
