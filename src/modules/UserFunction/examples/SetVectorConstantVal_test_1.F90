!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Functions with more components than the default counts

PROGRAM main
USE BaseType, ONLY: funcopt => TypeUserFunctionOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a constant vector with the largest allowed size
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: want(funcopt%maxVectorValue)
  REAL(DFP), ALLOCATABLE :: val(:)
  INTEGER(I4B) :: ii, n
  n = funcopt%maxVectorValue
  DO ii = 1, n
    want(ii) = REAL(ii, DFP)
  END DO
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%constant, numReturns=n)
  CALL obj%SetVectorConstantVal(want)
  CALL obj%Get(val=val)
  CALL OK(SIZE(val) .EQ. n, "SetVectorConstantVal: largest size")
  CALL OK(ALL(ABS(val - want) .LT. tol), &
          "SetVectorConstantVal: largest size, values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: one expression for each of four components
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(String) :: funcStr(4)
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%space, numArgs=1, numReturns=4)
  funcStr(1) = "x"
  funcStr(2) = "2*x"
  funcStr(3) = "3*x"
  funcStr(4) = "4*x"
  CALL obj%SetVectorEquationParser(funcStr=funcStr, var=["x"])
  CALL obj%Get(val=val, args=[2.0_DFP])
  CALL OK(ALL(ABS(val - [2.0_DFP, 4.0_DFP, 6.0_DFP, 8.0_DFP]) .LT. tol), &
          "SetVectorEquationParser: four components")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a constant matrix with the largest number of rows
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: want(funcopt%maxMatrixValue, 2)
  REAL(DFP), ALLOCATABLE :: val(:, :)
  INTEGER(I4B) :: ii, n
  n = funcopt%maxMatrixValue
  DO ii = 1, n
    want(ii, 1) = REAL(ii, DFP)
    want(ii, 2) = REAL(-ii, DFP)
  END DO
  CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                    argType=varopt%constant, numReturns=2 * n, &
                    returnShape=[n, 2])
  CALL obj%SetMatrixConstantVal(want)
  CALL obj%Get(val=val)
  CALL OK(ALL(SHAPE(val) .EQ. [n, 2]), "SetMatrixConstantVal: shape")
  CALL OK(ALL(ABS(val - want) .LT. tol), "SetMatrixConstantVal: values")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
