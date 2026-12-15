!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Matrix SpaceTime functions keep the time argument

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: Get with one coordinate and time
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  TYPE(String) :: funcStr(1, 1)
  REAL(DFP) :: xij(1, 1)
  CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                    argType=varopt%spacetime, numArgs=2, numReturns=1, &
                    returnShape=[1, 1])
  funcStr(1, 1) = "x+10*t"
  CALL obj%SetMatrixEquationParser(funcStr=funcStr, var=["x", "t"])
  xij(1, 1) = 1.0_DFP
  CALL obj%Get(fevar=fevar, xij=xij, times=[1.0_DFP])
  CALL OK(fevar%len .EQ. 1, "Get: matrix SpaceTime length")
  CALL OK(ABS(fevar%val(1) - 11.0_DFP) .LT. tol, &
          "Get: matrix SpaceTime value")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: matrix entries first, then points, then times; Get_ replaces them
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  TYPE(String) :: funcStr(1, 2)
  REAL(DFP) :: xij(2, 2)
  CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                    argType=varopt%spacetime, numArgs=3, numReturns=2, &
                    returnShape=[1, 2])
  funcStr(1, 1) = "x+10*t"
  funcStr(1, 2) = "y+10*t"
  CALL obj%SetMatrixEquationParser(funcStr=funcStr, var=["x", "y", "t"])
  xij(:, 1) = [1.0_DFP, 2.0_DFP]
  xij(:, 2) = [3.0_DFP, 4.0_DFP]

  CALL obj%Get(fevar=fevar, xij=xij, times=[1.0_DFP, 2.0_DFP])
  CALL OK(fevar%len .EQ. 8, "Get: matrix SpaceTime length, 2D")
  CALL OK(ALL(ABS(fevar%val(1:8) - &
                  [11.0_DFP, 12.0_DFP, 13.0_DFP, 14.0_DFP, &
                   21.0_DFP, 22.0_DFP, 23.0_DFP, 24.0_DFP]) .LT. tol), &
          "Get: matrix SpaceTime values, 2D")

  CALL obj%Get_(fevar=fevar, xij=xij, times=[3.0_DFP, 4.0_DFP])
  CALL OK(fevar%len .EQ. 8, "Get_: matrix SpaceTime length, 2D")
  CALL OK(ALL(ABS(fevar%val(1:8) - &
                  [31.0_DFP, 32.0_DFP, 33.0_DFP, 34.0_DFP, &
                   41.0_DFP, 42.0_DFP, 43.0_DFP, 44.0_DFP]) .LT. tol), &
          "Get_: matrix SpaceTime values, 2D")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: fewer coordinates than the default numArgs, time is still last
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  TYPE(String) :: funcStr(1, 1)
  REAL(DFP) :: xij(2, 1)
  CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                    argType=varopt%spacetime, numReturns=1, &
                    returnShape=[1, 1])
  funcStr(1, 1) = "x+y+10*t"
  CALL obj%SetMatrixEquationParser(funcStr=funcStr, &
                                   var=["x", "y", "z", "t"])
  xij(:, 1) = [1.0_DFP, 2.0_DFP]
  CALL obj%Get(fevar=fevar, xij=xij, times=[1.0_DFP])
  CALL OK(ABS(fevar%val(1) - 13.0_DFP) .LT. tol, &
          "Get: matrix SpaceTime, default numArgs")
  CALL obj%Get_(fevar=fevar, xij=xij, times=[2.0_DFP])
  CALL OK(ABS(fevar%val(1) - 23.0_DFP) .LT. tol, &
          "Get_: matrix SpaceTime, default numArgs")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
