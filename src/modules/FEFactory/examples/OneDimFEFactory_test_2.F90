!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: OneDimFEFactory picks the 1D element from a toml table

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEFactoryUtility, ONLY: OneDimFEFactory
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE OneDimOrthogonalFE_Class, ONLY: OneDimOrthogonalFE_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: baseInterpolation from the table
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: fe
  TYPE(toml_table) :: table
  LOGICAL :: isok
  CALL set_value(table, "baseContinuity", "H1")
  CALL set_value(table, "baseInterpolation", "Orthogonal")
  fe => OneDimFEFactory(table=table)
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (OneDimOrthogonalFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "orthogonal from table")
  DEALLOCATE (fe)
END BLOCK

! Test 2: an empty table gives the default, Lagrange
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: fe
  TYPE(toml_table) :: table
  LOGICAL :: isok
  fe => OneDimFEFactory(table=table)
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (OneDimLagrangeFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "Lagrange by default")
  DEALLOCATE (fe)
END BLOCK

END PROGRAM main
