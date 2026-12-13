!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import an element from a toml file
!
! The test reads the table `fe` of `ImportFromToml_test_1.toml`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="fe", &
                        filename="ImportFromToml_test_1.toml")

! Test 1: basis options
BLOCK
  CALL OK(obj%IsInitiated(), "element is initiated")
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is 3")
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "continuity is H1")
END BLOCK

! Test 2: quadrature options
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. ipopt%GaussLegendre, "quadrature type is GL")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

! Test 3: a second import replaces the first one
BLOCK
  CALL obj%ImportFromToml(tomlName="fe", &
                          filename="ImportFromToml_test_1.toml")
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is 3 after second import")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
