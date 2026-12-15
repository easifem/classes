!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: equationParser = false in a TOML table keeps the constant value
!
! The input is ImportFromToml_test_6.toml in the same directory.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_6.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a scalar without vars and expression
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val
  CALL obj%ImportFromToml(tomlName="scalarNoParser", filename=filename)
  CALL obj%Get(val=val)
  CALL OK(ABS(val - 2.0_DFP) .LT. tol, "ImportFromToml: scalar value")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the expression in the table is not used
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val
  CALL obj%ImportFromToml(tomlName="scalarUnusedExpression", &
                          filename=filename)
  CALL obj%Get(val=val, args=[1.0_DFP])
  CALL OK(ABS(val - 5.0_DFP) .LT. tol, "ImportFromToml: unused expression")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a vector without vars and expression
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL obj%ImportFromToml(tomlName="vectorNoParser", filename=filename)
  CALL obj%Get(val=val)
  CALL OK(ALL(ABS(val - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "ImportFromToml: vector value")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: a matrix without vars and expression
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:, :)
  CALL obj%ImportFromToml(tomlName="matrixNoParser", filename=filename)
  CALL obj%Get(val=val)
  CALL OK(ALL(ABS(val(1, :) - [3.0_DFP, 4.0_DFP]) .LT. tol), &
          "ImportFromToml: matrix value")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
