!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Equation parsers belong to one object and go away with it

PROGRAM main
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

! Test 1: a copy of a vector function keeps its parsers
BLOCK
  TYPE(UserFunction_) :: obj, copy
  TYPE(String) :: funcStr(2)
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%space, numArgs=1, numReturns=2)
  funcStr(1) = "2*x"
  funcStr(2) = "x+1"
  CALL obj%SetVectorEquationParser(funcStr=funcStr, var=["x"])
  copy = obj
  CALL obj%DEALLOCATE()
  CALL copy%Get(val=val, args=[3.0_DFP])
  CALL OK(ALL(ABS(val - [6.0_DFP, 4.0_DFP]) .LT. tol), &
          "Deallocate: copy of a vector function still works")
  CALL copy%DEALLOCATE()
  CALL OK(.NOT. copy%IsInitiated(), "Deallocate: vector copy cleared")
END BLOCK

! Test 2: new expressions in a matrix function do not change its copy
BLOCK
  TYPE(UserFunction_) :: obj, copy
  TYPE(String) :: funcStr(1, 2)
  REAL(DFP), ALLOCATABLE :: val(:, :)
  CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                    argType=varopt%space, numArgs=1, numReturns=2, &
                    returnShape=[1, 2])
  funcStr(1, 1) = "x"
  funcStr(1, 2) = "x*x"
  CALL obj%SetMatrixEquationParser(funcStr=funcStr, var=["x"])
  copy = obj
  funcStr(1, 1) = "10*x"
  funcStr(1, 2) = "20*x"
  CALL obj%SetMatrixEquationParser(funcStr=funcStr, var=["x"])
  CALL copy%Get(val=val, args=[3.0_DFP])
  CALL OK(ABS(val(1, 1) - 3.0_DFP) .LT. tol .AND. &
          ABS(val(1, 2) - 9.0_DFP) .LT. tol, &
          "SetMatrixEquationParser: copy keeps its expressions")
  CALL obj%Get(val=val, args=[3.0_DFP])
  CALL OK(ABS(val(1, 1) - 30.0_DFP) .LT. tol .AND. &
          ABS(val(1, 2) - 60.0_DFP) .LT. tol, &
          "SetMatrixEquationParser: new expressions")
  CALL obj%DEALLOCATE()
  CALL copy%DEALLOCATE()
END BLOCK

! Test 3: repeated set up and clean up, with a changing number of returns
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(String) :: funcStr(3)
  REAL(DFP), ALLOCATABLE :: val(:)
  INTEGER(I4B) :: ii, n
  LOGICAL :: isok
  funcStr(1) = "x"
  funcStr(2) = "2*x"
  funcStr(3) = "3*x"
  isok = .TRUE.
  DO ii = 1, 50
    n = MOD(ii, 3) + 1
    CALL obj%Initiate(name="v", returnType=varopt%vector, &
                      argType=varopt%space, numArgs=1, numReturns=n)
    CALL obj%SetVectorEquationParser(funcStr=funcStr(1:n), var=["x"])
    CALL obj%SetVectorEquationParser(funcStr=funcStr(1:n), var=["x"])
    CALL obj%Get(val=val, args=[2.0_DFP])
    isok = isok .AND. ABS(SUM(val) - REAL(n * (n + 1), DFP)) .LT. tol
    CALL obj%DEALLOCATE()
    CALL obj%DEALLOCATE()
  END DO
  CALL OK(isok, "Deallocate: repeated cycles")
END BLOCK

END PROGRAM main
