!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetMaxTotalQuadraturePoints of OneDimFEDOF with uniform order
!
! With the same order in all elements, the result equals the number of
! quadrature points the finite element has after SetFE.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)

CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=3)

CALL obj%Initiate(order=2, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Lagrange", &
                  fetype=TypeFEVariableOpt%scalar, &
                  ipType=TypeQuadratureOpt%equidistance, &
                  basisType=TypePolynomialOpt%monomial, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)

! Test 1: result matches the quadrature points of one element
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: feptr
  INTEGER(I4B) :: maxQuad, nips
  maxQuad = obj%GetMaxTotalQuadraturePoints()
  CALL OK(maxQuad .GT. 0, "GetMaxTotalQuadraturePoints: positive")

  CALL obj%SetFE(globalElement=1)
  feptr => obj%GetFEPointer()
  nips = feptr%GetTotalQuadraturePoints()
  CALL OK(maxQuad .EQ. nips, &
          "GetMaxTotalQuadraturePoints: equals points of element 1")
  feptr => NULL()
END BLOCK

! Test 2: the second call returns the stored value
BLOCK
  INTEGER(I4B) :: a, b
  a = obj%GetMaxTotalQuadraturePoints()
  b = obj%GetMaxTotalQuadraturePoints()
  CALL OK(a .EQ. b, "GetMaxTotalQuadraturePoints: second call same")
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
