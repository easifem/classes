!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Import matrix functions given by expressions from a TOML file
!
! The input is ImportFromToml_test_7.toml in the same directory.
! The tables have no value key.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_7.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a square matrix, each inner TOML array is one row
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val(2, 2), want(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%ImportFromToml(tomlName="matrixParser", filename=filename)
  CALL OK(obj%GetReturnType() .EQ. varopt%matrix, &
          "ImportFromToml: matrix returnType")
  val = 0.0_DFP
  CALL obj%Get_(val=val, nrow=nrow, ncol=ncol, args=[3.0_DFP])
  want(1, :) = [3.0_DFP, 6.0_DFP]
  want(2, :) = [9.0_DFP, 12.0_DFP]
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "ImportFromToml: square shape")
  CALL OK(ALL(ABS(val - want) .LT. tol), "ImportFromToml: square values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a rectangular matrix of two variables
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val(2, 3), want(2, 3)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%ImportFromToml(tomlName="matrixParserRectangular", &
                          filename=filename)
  val = 0.0_DFP
  CALL obj%Get_(val=val, nrow=nrow, ncol=ncol, args=[5.0_DFP, 2.0_DFP])
  want(1, :) = [5.0_DFP, 2.0_DFP, 7.0_DFP]
  want(2, :) = [3.0_DFP, 10.0_DFP, 1.0_DFP]
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, &
          "ImportFromToml: rectangular shape")
  CALL OK(ALL(ABS(val - want) .LT. tol), &
          "ImportFromToml: rectangular values")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
