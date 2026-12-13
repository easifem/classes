!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Display a user function, an array and a pointer-wrapper array

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE UserFunction_Class, ONLY: UserFunctionDisplay
USE UserFunction_Class, ONLY: UserFunctionPointer_
IMPLICIT NONE

INTEGER(I4B) :: nlineInit

CALL e%SetQuietMode(math%yes)

! Test 1: an initiated constant function prints its data
BLOCK
  TYPE(UserFunction_) :: obj
  INTEGER(I4B) :: unitNo
  CALL obj%Initiate(name="load", returnType=varopt%scalar, &
                    argType=varopt%constant)
  CALL obj%SetScalarConstantVal(2.0_DFP)
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Display("UserFunction", unitNo=unitNo)
  nlineInit = CountLines(unitNo)
  CLOSE (unitNo)
  CALL OK(nlineInit .GT. 2, "Display: initiated object prints its data")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: an object that is not initiated prints less
BLOCK
  TYPE(UserFunction_) :: obj
  INTEGER(I4B) :: unitNo, nline
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Display("UserFunction", unitNo=unitNo)
  nline = CountLines(unitNo)
  CLOSE (unitNo)
  CALL OK(nline .GE. 1 .AND. nline .LT. nlineInit, &
          "Display: message and isInit only")
END BLOCK

! Test 3: an array prints every element
BLOCK
  TYPE(UserFunction_) :: obj(2)
  INTEGER(I4B) :: unitNo, nline
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL UserFunctionDisplay(obj, "functions", unitNo)
  nline = CountLines(unitNo)
  CLOSE (unitNo)
  CALL OK(nline .GE. 4, "UserFunctionDisplay: array")
END BLOCK

! Test 4: pointer wrappers print their association status
BLOCK
  TYPE(UserFunction_), TARGET :: target
  TYPE(UserFunctionPointer_) :: obj(2)
  INTEGER(I4B) :: unitNo, nline
  obj(1)%ptr => target
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL UserFunctionDisplay(obj, "functions", unitNo)
  nline = CountLines(unitNo)
  CLOSE (unitNo)
  CALL OK(nline .GE. 4, "UserFunctionDisplay: pointer wrappers")
END BLOCK

CONTAINS

!> Number of lines written to unitNo
FUNCTION CountLines(unitNo) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ios
  CHARACTER(256) :: line, iomsg
  REWIND (unitNo)
  ans = 0
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    ans = ans + 1
  END DO readLoop
END FUNCTION CountLines

END PROGRAM main
