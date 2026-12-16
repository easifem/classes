!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the number of basis functions of a 3D Lagrange space
!
! obj%GetTotalBasis() of LagrangeSpace3D_ returns one basis function per
! interpolation point, and 0 for an empty space.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE LagrangeSpace3D_Class, ONLY: LagrangeSpace3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeSpace3D_) :: obj
REAL(DFP) :: x(3, 4)

CALL e%SetQuietMode(math%yes)

x = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
             0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
            [3, 4])

! Test 1: a space that is not initiated has no basis functions
CALL OK(obj%GetTotalBasis() .EQ. 0_I4B, "not initiated: 0")

! Test 2: a linear tetrahedron has four
CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                  varname3="z", elemType=Tetrahedron)
CALL OK(obj%GetTotalBasis() .EQ. 4_I4B, "linear tetrahedron: 4")

! Test 3: the space is empty again after Deallocate
CALL obj%Deallocate()
CALL OK(obj%GetTotalBasis() .EQ. 0_I4B, "after Deallocate: 0")

END PROGRAM main
