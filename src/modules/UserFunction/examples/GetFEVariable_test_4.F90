!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Get_ overwrites an existing FEVariable_ with new values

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

! Test 1: a scalar constant is replaced, not added
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  CALL obj%Initiate(name="s", returnType=varopt%scalar, &
                    argType=varopt%constant)
  CALL obj%SetScalarConstantVal(2.0_DFP)
  CALL obj%Get(fevar=fevar)
  CALL obj%SetScalarConstantVal(3.0_DFP)
  CALL obj%Get_(fevar=fevar)
  CALL OK(ABS(fevar%val(1) - 3.0_DFP) .LT. tol, &
          "Get_: scalar Constant overwritten")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: scalar Space values at new points replace the old ones
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  REAL(DFP) :: xij(1, 3)
  CALL obj%Initiate(name="s", returnType=varopt%scalar, &
                    argType=varopt%space, numArgs=1)
  CALL obj%SetScalarEquationParser(funcStr="2*x", var=["x"])
  xij(1, :) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL obj%Get(fevar=fevar, xij=xij)
  xij(1, :) = [4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL obj%Get_(fevar=fevar, xij=xij)
  CALL OK(fevar%len .EQ. 3, "Get_: scalar Space length")
  CALL OK(ALL(ABS(fevar%val(1:3) - [8.0_DFP, 10.0_DFP, 12.0_DFP]) &
              .LT. tol), "Get_: scalar Space values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: vector Time values replace the old ones
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  TYPE(String) :: funcStr(2)
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%time, numArgs=1, numReturns=2)
  funcStr(1) = "t"
  funcStr(2) = "t*t"
  CALL obj%SetVectorEquationParser(funcStr=funcStr, var=["t"])
  CALL obj%Get(fevar=fevar, times=[1.0_DFP, 2.0_DFP])
  CALL obj%Get_(fevar=fevar, times=[3.0_DFP, 4.0_DFP])
  CALL OK(fevar%len .EQ. 4, "Get_: vector Time length")
  CALL OK(ALL(ABS(fevar%val(1:4) - &
                  [3.0_DFP, 9.0_DFP, 4.0_DFP, 16.0_DFP]) .LT. tol), &
          "Get_: vector Time values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: scalar SpaceTime with three coordinates and time
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(FEVariable_) :: fevar
  REAL(DFP) :: xij(3, 1)
  CALL obj%Initiate(name="s", returnType=varopt%scalar, &
                    argType=varopt%spacetime, numArgs=4)
  CALL obj%SetScalarEquationParser(funcStr="x+y+z+t", &
                                   var=["x", "y", "z", "t"])
  xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL obj%Get(fevar=fevar, xij=xij, times=[0.0_DFP, 10.0_DFP])
  CALL obj%Get_(fevar=fevar, xij=xij, times=[1.0_DFP, 2.0_DFP])
  CALL OK(ALL(ABS(fevar%val(1:2) - [7.0_DFP, 8.0_DFP]) .LT. tol), &
          "Get_: scalar SpaceTime values")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
