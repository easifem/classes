!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import an element from a toml table
!
! The test reads the table `fe` of `ImportFromToml_test_1.toml` and
! passes it to `ImportFromToml(table=...)`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename="ImportFromToml_test_1.toml")
node => NULL()
CALL toml_get(table, "fe", node)

! Test 1: the table exists
BLOCK
  CALL OK(ASSOCIATED(node), "table [fe] found")
END BLOCK

CALL obj%ImportFromToml(table=node)

! Test 2: basis options
BLOCK
  INTEGER(I4B) :: ipType
  CALL obj%GetParam(ipType=ipType)
  CALL OK(obj%IsInitiated(), "element is initiated")
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is 3")
  CALL OK(ipType .EQ. ipopt%Equidistance, "ipType is equidistance")
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", "interpolation is LAGR")
END BLOCK

! Test 3: quadrature options from [fe.quadOpt]
BLOCK
  CALL OK(obj%GetQuadratureOrder() .EQ. 6_I4B, "quadrature order is 6")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
