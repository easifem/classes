!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the number of basis polynomials of a 2D Lagrange space
!
! obj%GetTotalBasis() of LagrangeSpace2D_ returns the number of Lagrange
! polynomials, one per interpolation point. It is 0 for an empty space.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE LagrangeSpace2D_Class, ONLY: LagrangeSpace2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeSpace2D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a space that is not initiated has no basis
BLOCK
  CALL OK(obj%GetTotalBasis() .EQ. 0_I4B, "empty: 0")
END BLOCK

! Test 2: linear triangle
BLOCK
  REAL(DFP) :: x(2, 3)

  x = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [2, 3])
  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    elemType=Triangle)
  CALL OK(obj%GetTotalBasis() .EQ. 3_I4B, "triangle: 3")
END BLOCK

! Test 3: bilinear quadrangle
BLOCK
  REAL(DFP) :: x(2, 4)

  x = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
               1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])
  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    elemType=Quadrangle)
  CALL OK(obj%GetTotalBasis() .EQ. 4_I4B, "quadrangle: 4")
END BLOCK

! Test 4: Deallocate resets the number to 0
BLOCK
  CALL obj%Deallocate()
  CALL OK(obj%GetTotalBasis() .EQ. 0_I4B, "after Deallocate: 0")
END BLOCK

END PROGRAM main
