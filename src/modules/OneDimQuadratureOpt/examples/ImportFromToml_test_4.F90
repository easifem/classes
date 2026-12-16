!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Import a toml table that has both order and nips

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: nips sizes the rule when both keys are present
BLOCK
  TYPE(toml_table) :: table
  CALL set_value(table, "quadratureType", "GaussLegendre")
  CALL set_value(table, "order", 3_I4B)
  CALL set_value(table, "nips", 5_I4B)
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 5_I4B, "5 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "order is not in use")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
