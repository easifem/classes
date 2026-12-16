!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Import OneDimBasisOpt from the sample toml file
!
! ImportFromToml_test_3.toml is a copy of the sample file
! src/submodules/OneDimBasisOpt/src/OneDimBasisOpt.toml.
! It lists every key and its default value.

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="basis", &
                        filename="ImportFromToml_test_3.toml")

! Test 1: basis options
BLOCK
  INTEGER(I4B) :: ipType, basisType
  REAL(DFP) :: lambda
  CALL obj%GetParam(ipType=ipType, basisType=basisType, lambda=lambda)
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "case name is H1LAGR")
  CALL OK(obj%GetOrder() .EQ. 1_I4B, "order is 1")
  CALL OK(ipType .EQ. ipopt%Equidistance, "ipType is equidistance")
  CALL OK(basisType .EQ. polyopt%Monomial, "basisType is monomial")
  CALL OK(ABS(lambda - 0.5_DFP) .LT. tol, "lambda is 0.5")
END BLOCK

! Test 2: quadrature options, the rule is set by order only
BLOCK
  REAL(DFP) :: lambda
  CALL obj%GetParam(quadratureLambda=lambda)
  CALL OK(ABS(lambda - 0.5_DFP) .LT. tol, "quadrature lambda is 0.5")
  CALL OK(obj%GetQuadratureOrder() .EQ. 2_I4B, "quadrature order is 2")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, "2 points")
END BLOCK

! Test 3: the quadrature points are in the biunit line
BLOCK
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: x
  x = 1.0_DFP / SQRT(3.0_DFP)
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL OK(ABS(quad%points(1, 1) + x) .LT. tol, "point 1 is -1/sqrt(3)")
  CALL OK(ABS(quad%points(1, 2) - x) .LT. tol, "point 2 is 1/sqrt(3)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
