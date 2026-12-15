!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Scalar SpaceTime functions with five arguments

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(UserFunction_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(name="s", returnType=varopt%scalar, &
                  argType=varopt%spacetime, numArgs=5)

! Test 1: four coordinates and time
BLOCK
  TYPE(FEVariable_) :: fevar
  REAL(DFP) :: xij(4, 2)
  CALL obj%SetScalarEquationParser(funcStr="x+y+z+w+100*t", &
                                   var=["x", "y", "z", "w", "t"])
  xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  xij(:, 2) = [5.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP]

  CALL obj%Get(fevar=fevar, xij=xij, times=[1.0_DFP, 2.0_DFP])
  CALL OK(ALL(ABS(fevar%val(1:4) - &
                  [110.0_DFP, 126.0_DFP, 210.0_DFP, 226.0_DFP]) .LT. tol), &
          "Get: four coordinates and time")

  CALL obj%Get_(fevar=fevar, xij=xij, times=[3.0_DFP, 4.0_DFP])
  CALL OK(fevar%len .EQ. 4, "Get_: length")
  CALL OK(ALL(ABS(fevar%val(1:4) - &
                  [310.0_DFP, 326.0_DFP, 410.0_DFP, 426.0_DFP]) .LT. tol), &
          "Get_: four coordinates and time")
END BLOCK

! Test 2: two coordinates, the time fills the last three arguments
BLOCK
  TYPE(FEVariable_) :: fevar
  REAL(DFP) :: xij(2, 1)
  CALL obj%SetScalarEquationParser(funcStr="x+y+100*t", &
                                   var=["x", "y", "z", "w", "t"])
  xij(:, 1) = [1.0_DFP, 2.0_DFP]
  CALL obj%Get(fevar=fevar, xij=xij, times=[1.0_DFP])
  CALL obj%Get_(fevar=fevar, xij=xij, times=[2.0_DFP])
  CALL OK(ABS(fevar%val(1) - 203.0_DFP) .LT. tol, &
          "Get_: two coordinates and time")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
