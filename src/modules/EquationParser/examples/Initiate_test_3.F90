!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Length limits of the function string and the variable names
!
! A variable name has at most TypeUserFunctionOpt%maxVarLen characters,
! and a function string at most TypeUserFunctionOpt%maxlen. A debug
! build raises an error for longer input. SetStopOnError(.FALSE.) lets
! the program go on, so the test can count the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeUserFunctionOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: maxLen = TypeUserFunctionOpt%maxlen
INTEGER(I4B), PARAMETER :: maxVarLen = TypeUserFunctionOpt%maxVarLen
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(EquationParser_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: a name with the largest length is valid
! The blanks at the end of names(1) do not count.
BLOCK
  CHARACTER(maxVarLen + 4) :: names(1)
  REAL(DFP) :: ans
  names(1) = REPEAT("a", maxVarLen)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(funcStr=TRIM(names(1))//"+1", var=names)
  ans = obj%Evaluate([2.0_DFP])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "Initiate: longest name, no error")
  CALL OK(ABS(ans - 3.0_DFP) .LT. tol, "Initiate: longest name, value")
END BLOCK

! Test 2: a name that is one character too long
! The expression does not use it, so only the length is wrong.
BLOCK
  CHARACTER(maxVarLen + 1) :: names(2)
  names(1) = "x"
  names(2) = REPEAT("a", maxVarLen + 1)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(funcStr="x+1", var=names)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Initiate: name too long, one error")
END BLOCK

! Test 3: a function string with the largest length is valid
BLOCK
  CHARACTER(maxLen) :: expr
  REAL(DFP) :: ans
  expr = "x+1"
  expr(maxLen - 1:maxLen) = "+1"
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(funcStr=expr, var=["x"])
  ans = obj%Evaluate([2.0_DFP])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "Initiate: longest string, no error")
  CALL OK(ABS(ans - 4.0_DFP) .LT. tol, "Initiate: longest string, value")
END BLOCK

! Test 4: a function string that is too long
! Its first maxLen characters are the valid string x+1.
BLOCK
  CHARACTER(maxLen + 2) :: expr
  expr = "x+1"
  expr(maxLen + 1:maxLen + 2) = "+1"
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(funcStr=expr, var=["x"])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Initiate: string too long, one error")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
