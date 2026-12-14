!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Build nodal FEVariable_ values from user functions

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

! Test 1: a constant vector gives one value per component
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%constant, numReturns=2)
  CALL obj%SetVectorConstantVal([1.0_DFP, 2.0_DFP])
  CALL obj%Get(fevar=fevar)
  CALL OK(fevar%len .EQ. 2, "Get: vector Constant length")
  CALL OK(ALL(ABS(fevar%val(1:2) - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "Get: vector Constant values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a scalar Time function, one value per time
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  CALL obj%Initiate(name="s", returnType=varopt%scalar, &
                    argType=varopt%time, numArgs=1)
  CALL obj%SetScalarEquationParser(funcStr="10*t", var=["t"])
  CALL obj%Get(fevar=fevar, times=[0.5_DFP, 1.0_DFP, 2.0_DFP])
  CALL OK(fevar%len .EQ. 3, "Get: scalar Time length")
  CALL OK(ALL(ABS(fevar%val(1:3) - [5.0_DFP, 10.0_DFP, 20.0_DFP]) &
              .LT. tol), "Get: scalar Time values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a vector Space function, components first, then points
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  TYPE(String) :: funcStr(2)
  REAL(DFP) :: xij(2, 2)
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%space, numArgs=2, numReturns=2)
  funcStr(1) = "x+y"
  funcStr(2) = "x-y"
  CALL obj%SetVectorEquationParser(funcStr=funcStr, var=["x", "y"])
  xij(:, 1) = [1.0_DFP, 2.0_DFP]
  xij(:, 2) = [5.0_DFP, 3.0_DFP]
  CALL obj%Get(fevar=fevar, xij=xij)
  CALL OK(fevar%len .EQ. 4, "Get: vector Space length")
  CALL OK(ALL(ABS(fevar%val(1:4) - &
                  [3.0_DFP, -1.0_DFP, 8.0_DFP, 2.0_DFP]) .LT. tol), &
          "Get: vector Space values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: a matrix Space function, matrix entries first, then points
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  TYPE(String) :: funcStr(1, 2)
  REAL(DFP) :: xij(2, 2)
  CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                    argType=varopt%space, numArgs=2, numReturns=2, &
                    returnShape=[1, 2])
  funcStr(1, 1) = "x"
  funcStr(1, 2) = "y"
  CALL obj%SetMatrixEquationParser(funcStr=funcStr, var=["x", "y"])
  xij(:, 1) = [1.0_DFP, 2.0_DFP]
  xij(:, 2) = [3.0_DFP, 4.0_DFP]
  CALL obj%Get(fevar=fevar, xij=xij)
  CALL OK(fevar%len .EQ. 4, "Get: matrix Space length")
  CALL OK(ALL(ABS(fevar%val(1:4) - &
                  [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
          "Get: matrix Space values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: a scalar SpaceTime function, points first, then times
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  REAL(DFP) :: xij(1, 2)
  CALL obj%Initiate(name="s", returnType=varopt%scalar, &
                    argType=varopt%spacetime, numArgs=2)
  CALL obj%SetScalarEquationParser(funcStr="x+10*t", var=["x", "t"])
  xij(1, :) = [1.0_DFP, 2.0_DFP]
  CALL obj%Get(fevar=fevar, xij=xij, times=[0.0_DFP, 1.0_DFP])
  CALL OK(fevar%len .EQ. 4, "Get: scalar SpaceTime length")
  CALL OK(ALL(ABS(fevar%val(1:4) - &
                  [1.0_DFP, 2.0_DFP, 11.0_DFP, 12.0_DFP]) .LT. tol), &
          "Get: scalar SpaceTime values")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
