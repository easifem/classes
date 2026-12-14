!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a time FEDOF with H1 hierarchical basis of order 3
!
! A hierarchical basis is not Lagrange, so ipType is not needed. The
! case name is "H1HIER" and the total DOF is order + 1 = 4.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

TYPE(TimeFEDOF_) :: obj
INTEGER(I4B), PARAMETER :: order = 3

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  order=order, baseContinuity="H1", baseInterpolation="Hierarchical", &
  feType=TypeFEVariableOpt%scalar, &
  quadratureType=TypeQuadratureOpt%gaussLegendre)

! Test 1: object is initiated
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
END BLOCK

! Test 2: total DOF and cell order
BLOCK
  CALL OK(obj%GetTotalDOF() .EQ. order + 1, "GetTotalDOF")
  CALL OK(obj%GetCellOrder() .EQ. order, "GetCellOrder")
END BLOCK

! Test 3: not a Lagrange basis
BLOCK
  CALL OK(.NOT. obj%IsLagrange(), "IsLagrange is false")
  CALL OK(obj%GetBaseInterpolation() .EQ. "HIER", &
          "GetBaseInterpolation")
END BLOCK

! Test 4: case name
BLOCK
  CALL OK(obj%GetCaseName() .EQ. "H1HIER", "GetCaseName")
END BLOCK

! Test 5: a second Initiate replaces the first one
BLOCK
  CALL obj%Initiate( &
    order=1, baseContinuity="H1", baseInterpolation="Hierarchical", &
    feType=TypeFEVariableOpt%scalar, &
    quadratureType=TypeQuadratureOpt%gaussLegendre)
  CALL OK(obj%GetTotalDOF() .EQ. 2, "re-Initiate: GetTotalDOF")
  CALL OK(obj%GetCellOrder() .EQ. 1, "re-Initiate: GetCellOrder")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
