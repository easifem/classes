!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a time FEDOF with H1 Lagrange basis of order 2
!
! An order-2 Lagrange time element has three DOFs. The test also checks
! the getters that read the state set by Initiate.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

TYPE(TimeFEDOF_) :: obj
CLASS(AbstractOneDimFE_), POINTER :: fe
INTEGER(I4B), PARAMETER :: order = 2

CALL e%SetQuietMode(math%yes)

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "IsInitiated before Initiate")
END BLOCK

CALL obj%Initiate( &
  order=order, baseContinuity="H1", baseInterpolation="Lagrange", &
  feType=TypeFEVariableOpt%scalar, &
  ipType=TypeQuadratureOpt%equidistance, &
  basisType=TypePolynomialOpt%monomial, &
  quadratureType=TypeQuadratureOpt%gaussLegendre)

! Test 2: object is initiated
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated after Initiate")
END BLOCK

! Test 3: total DOF is order + 1
BLOCK
  CALL OK(obj%GetTotalDOF() .EQ. order + 1, "GetTotalDOF")
END BLOCK

! Test 4: cell order
BLOCK
  CALL OK(obj%GetCellOrder() .EQ. order, "GetCellOrder")
END BLOCK

! Test 5: base interpolation is stored as the first four letters
BLOCK
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", &
          "GetBaseInterpolation")
  CALL OK(obj%IsLagrange(), "IsLagrange")
END BLOCK

! Test 6: base continuity
BLOCK
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "GetBaseContinuity")
END BLOCK

! Test 7: case name is continuity followed by interpolation
BLOCK
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "GetCaseName")
END BLOCK

! Test 8: FE pointer is associated and has the same order
BLOCK
  fe => obj%GetFEPointer()
  CALL OK(ASSOCIATED(fe), "GetFEPointer: associated")
  CALL OK(fe%GetOrder() .EQ. order, "GetFEPointer: order")
  fe => NULL()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
