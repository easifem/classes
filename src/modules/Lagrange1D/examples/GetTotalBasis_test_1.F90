!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the number of basis polynomials of a 1D Lagrange space
!
! obj%GetTotalBasis() of LagrangeSpace1D_ returns the number of basis
! polynomials, one for each point. An empty space returns 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LagrangeSpace1D_Class, ONLY: LagrangeSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a space that is not initiated has no basis
CALL OK(obj%GetTotalBasis() .EQ. 0_I4B, "not initiated: 0")

! Test 2: three points give three basis polynomials
CALL obj%Initiate(x=[-1.0_DFP, 0.0_DFP, 1.0_DFP], order=2_I4B, &
                  varname="x")
CALL OK(obj%GetTotalBasis() .EQ. 3_I4B, "three points: 3")

! Test 3: one point gives one basis polynomial
CALL obj%Initiate(x=[0.5_DFP], order=0_I4B, varname="x")
CALL OK(obj%GetTotalBasis() .EQ. 1_I4B, "one point: 1")

! Test 4: Deallocate removes the basis
CALL obj%DEALLOCATE()
CALL OK(obj%GetTotalBasis() .EQ. 0_I4B, "after Deallocate: 0")

END PROGRAM main
