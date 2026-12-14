!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetCaseName and GetBaseInterpolation of OneDimFEDOF

PROGRAM main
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

CALL e%SetQuietMode(math%yes)

CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

! Test 1: H1 Lagrange gives case name H1LAGR
BLOCK
  CALL obj%Initiate(order=2, mesh=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    fetype=TypeFEVariableOpt%scalar, &
                    ipType=TypeQuadratureOpt%equidistance, &
                    basisType=TypePolynomialOpt%monomial, &
                    quadratureType=TypeQuadratureOpt%gaussLegendre)
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "GetCaseName: H1LAGR")
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", &
          "GetBaseInterpolation: LAGR")
END BLOCK

! Test 2: H1 Hierarchical gives case name H1HIER
BLOCK
  CALL obj%Initiate(order=2, mesh=dom, baseContinuity="H1", &
                    baseInterpolation="Hierarchical", &
                    quadratureType=TypeQuadratureOpt%gaussLegendre)
  CALL OK(obj%GetCaseName() .EQ. "H1HIER", "GetCaseName: H1HIER")
  CALL OK(obj%GetBaseInterpolation() .EQ. "HIER", &
          "GetBaseInterpolation: HIER")
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
