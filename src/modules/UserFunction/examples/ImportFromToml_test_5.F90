!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Import matrix, vector and scalar functions from a TOML file
!
! The input is ImportFromToml_test_5.toml in the same directory.

PROGRAM main
USE BaseType, ONLY: funcopt => TypeUserFunctionOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_5.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a constant matrix, each inner TOML array is one row
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:, :)
  REAL(DFP) :: want(2, 2)
  CALL obj%ImportFromToml(tomlName="matrixConstant", filename=filename)
  CALL OK(obj%IsInitiated(), "ImportFromToml: matrix initiated")
  CALL OK(obj%GetName() .EQ. "stiffness", "ImportFromToml: matrix name")
  CALL OK(obj%GetReturnType() .EQ. varopt%matrix, &
          "ImportFromToml: matrix returnType")
  CALL OK(ALL(obj%GetReturnShape() .EQ. [2, 2]), &
          "ImportFromToml: matrix returnShape")
  CALL obj%Get(val=val)
  want(1, :) = [1.0_DFP, 2.0_DFP]
  want(2, :) = [3.0_DFP, 4.0_DFP]
  CALL OK(ALL(ABS(val - want) .LT. tol), "ImportFromToml: matrix value")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a vector given by one expression per component
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val(2)
  INTEGER(I4B) :: tsize
  CALL obj%ImportFromToml(tomlName="vectorParser", filename=filename)
  CALL OK(obj%GetArgType() .EQ. varopt%space, &
          "ImportFromToml: vector argType")
  CALL OK(obj%GetNumArgs() .EQ. 1, "ImportFromToml: vector numArgs")
  CALL OK(obj%GetNumReturns() .EQ. 2, "ImportFromToml: vector numReturns")
  CALL obj%Get_(val=val, tsize=tsize, args=[3.0_DFP])
  CALL OK(ALL(ABS(val - [3.0_DFP, 6.0_DFP]) .LT. tol), &
          "ImportFromToml: vector expressions")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: omitted name and counts take their defaults
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val
  CALL obj%ImportFromToml(tomlName="scalarDefaults", filename=filename)
  CALL OK(obj%GetName() .EQ. "UserFunction", &
          "ImportFromToml: default name")
  CALL OK(obj%GetNumArgs() .EQ. funcopt%timeFuncArgs, &
          "ImportFromToml: default numArgs")
  CALL OK(obj%GetNumReturns() .EQ. funcopt%scalarFuncNumReturns, &
          "ImportFromToml: default numReturns")
  CALL obj%Get(val=val, args=[2.0_DFP])
  CALL OK(ABS(val - 3.0_DFP) .LT. tol, "ImportFromToml: scalar expression")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
