!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetFE of OneDimFEDOF sets the order and quadrature order of fe
!
! SetFE copies the order of an element into the finite element.
! The quadrature order is scaleForQuadOrder times the element order
! (default scale 2).

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
CLASS(AbstractOneDimFE_), POINTER :: feptr

CALL e%SetQuietMode(math%yes)

CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

! element 1 has order 1, element 2 has order 3
CALL obj%Initiate(order=[1, 3], mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Lagrange", &
                  fetype=TypeFEVariableOpt%scalar, &
                  ipType=TypeQuadratureOpt%equidistance, &
                  basisType=TypePolynomialOpt%monomial, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)

feptr => obj%GetFEPointer()

! Test 1: SetFE for element 2
BLOCK
  CALL obj%SetFE(globalElement=2)
  CALL OK(feptr%GetOrder() .EQ. 3, "SetFE(2): order 3")
  CALL OK(feptr%GetQuadratureOrder() .EQ. 6, &
          "SetFE(2): quadrature order 6")
END BLOCK

! Test 2: SetFE for element 1
BLOCK
  CALL obj%SetFE(globalElement=1, islocal=math%yes)
  CALL OK(feptr%GetOrder() .EQ. 1, "SetFE(1): order 1")
  CALL OK(feptr%GetQuadratureOrder() .EQ. 2, &
          "SetFE(1): quadrature order 2")
END BLOCK

! Test 3: scaleForQuadOrder changes the quadrature order
BLOCK
  CALL obj%Initiate(order=2, mesh=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    quadratureType=TypeQuadratureOpt%gaussLegendre, &
                    scaleForQuadOrder=3)
  feptr => obj%GetFEPointer()
  CALL obj%SetFE(globalElement=1)
  CALL OK(feptr%GetOrder() .EQ. 2, "scale 3: order 2")
  CALL OK(feptr%GetQuadratureOrder() .EQ. 6, &
          "scale 3: quadrature order 6")
END BLOCK

feptr => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
