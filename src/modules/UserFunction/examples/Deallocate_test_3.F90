!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: A cleared or re-initiated user function has no backend

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE(UserFunction_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate drops the constant backend
CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                  argType=varopt%space, numArgs=1)
CALL obj%SetScalarConstantVal(2.0_DFP)
CALL OK(.NOT. HasNoBackend(obj), "SetScalarConstantVal: backend is set")
CALL obj%Initiate(name="g", returnType=varopt%scalar, &
                  argType=varopt%space, numArgs=1)
CALL OK(HasNoBackend(obj), "Initiate: constant backend dropped")

! Test 2: Initiate drops the equation-parser backend
CALL obj%SetScalarEquationParser(funcStr="2*x", var=["x"])
CALL OK(.NOT. HasNoBackend(obj), "SetScalarEquationParser: backend is set")
CALL obj%Initiate(name="h", returnType=varopt%scalar, &
                  argType=varopt%space, numArgs=1)
CALL OK(HasNoBackend(obj), "Initiate: equation-parser backend dropped")

! Test 3: a new setter makes the function usable again
BLOCK
  REAL(DFP) :: val
  CALL obj%SetScalarEquationParser(funcStr="3*x", var=["x"])
  CALL obj%Get(val=val, args=[2.0_DFP])
  CALL OK(ABS(val - 6.0_DFP) .LT. 1.0E-10_DFP, "Get: after a new setter")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

!> True if Display reports that func has no evaluation backend
FUNCTION HasNoBackend(func) RESULT(ans)
  TYPE(UserFunction_), INTENT(IN) :: func
  LOGICAL :: ans
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: line, iomsg
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL func%Display("func", unitNo=unitNo)
  REWIND (unitNo)
  ans = .FALSE.
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, "engineID: NOT FOUND") .GT. 0) ans = .TRUE.
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION HasNoBackend

END PROGRAM main
