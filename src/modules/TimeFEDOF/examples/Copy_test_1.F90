!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy a time FEDOF with Copy and with the assignment operator
!
! Copy copies all the scalar data and the finite element. The copy has
! its own element, so deallocating the copy leaves the source as it was.
! It also works on an initiated object and in obj = obj.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

TYPE(TimeFEDOF_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  order=2, baseContinuity="H1", baseInterpolation="Lagrange", &
  feType=TypeFEVariableOpt%scalar, &
  ipType=TypeQuadratureOpt%equidistance, &
  basisType=TypePolynomialOpt%monomial, &
  quadratureType=TypeQuadratureOpt%gaussLegendre, &
  scaleForQuadOrder=3)

! Test 1: Copy gives the same data
BLOCK
  TYPE(TimeFEDOF_) :: obj2
  CALL obj2%Copy(obj)
  CALL OK(obj2%IsInitiated(), "Copy: IsInitiated")
  CALL OK(obj2%GetTotalDOF() .EQ. obj%GetTotalDOF(), "Copy: GetTotalDOF")
  CALL OK(obj2%GetCellOrder() .EQ. obj%GetCellOrder(), &
          "Copy: GetCellOrder")
  CALL OK(obj2%GetCaseName() .EQ. obj%GetCaseName(), &
          "Copy: GetCaseName")
  CALL OK(obj2%IsLagrange() .EQV. obj%IsLagrange(), "Copy: IsLagrange")
  CALL OK(obj2%GetMaxTotalConnectivity() .EQ. 3, &
          "Copy: GetMaxTotalConnectivity")
  CALL obj2%DEALLOCATE()
END BLOCK

! Test 2: the copy has its own FE object
BLOCK
  TYPE(TimeFEDOF_) :: obj2
  CLASS(AbstractOneDimFE_), POINTER :: fe1, fe2
  CALL obj2%Copy(obj)
  fe1 => obj%GetFEPointer()
  fe2 => obj2%GetFEPointer()
  CALL OK(.NOT. ASSOCIATED(fe1, fe2), "Copy: own FE object")
  CALL OK(fe2%GetOrder() .EQ. 2, "Copy: order of the FE object")

  ! Copy into an initiated object frees its old element
  CALL obj2%Copy(obj)
  CALL obj2%DEALLOCATE()
  CALL OK(fe1%GetOrder() .EQ. 2, "Copy: source is independent")
  CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 4, &
          "Copy: quadrature points of the source")
  fe1 => NULL()
  fe2 => NULL()
END BLOCK

! Test 3: assignment operator gives the same data
BLOCK
  TYPE(TimeFEDOF_) :: obj2
  obj2 = obj
  CALL OK(obj2%GetTotalDOF() .EQ. 3, "Assignment: GetTotalDOF")
  CALL OK(obj2%GetBaseContinuity() .EQ. "H1", &
          "Assignment: GetBaseContinuity")
  CALL OK(obj2%GetBaseInterpolation() .EQ. "LAGR", &
          "Assignment: GetBaseInterpolation")
  obj2 = obj2
  CALL obj2%SetFE()
  CALL OK(obj2%GetMaxTotalQuadraturePoints() .EQ. 4, &
          "Assignment: obj = obj keeps the element")
  CALL obj2%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
