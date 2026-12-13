!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import OneDimBasisOpt and its quadrature from a toml file

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! The file has a [basis] table with a [basis.quadOpt] sub-table.
CALL obj%ImportFromToml(tomlName="basis", &
                        filename="ImportFromToml_test_2.toml")

! Test 1: basis options
BLOCK
  INTEGER(I4B) :: ipType, basisType
  CALL obj%GetParam(ipType=ipType, basisType=basisType)
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "case name is H1LAGR")
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is 3")
  CALL OK(obj%GetTotalDOF() .EQ. 4_I4B, "tdof is 4")
  CALL OK(ipType .EQ. ipopt%Equidistance, "ipType is equidistance")
  CALL OK(basisType .EQ. polyopt%Monomial, "basisType is monomial")
END BLOCK

! Test 2: quadrature options from [basis.quadOpt]
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. ipopt%GaussLegendre, "quadrature type is GL")
  CALL OK(obj%GetQuadratureOrder() .EQ. 6_I4B, "quadrature order is 6")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
