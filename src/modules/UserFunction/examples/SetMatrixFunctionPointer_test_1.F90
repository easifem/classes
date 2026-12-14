!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Evaluate a matrix function given by a Fortran callback

PROGRAM main
USE BaseType, ONLY: InterfaceMatrixSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE(UserFunction_) :: obj
PROCEDURE(InterfaceMatrixSubroutine), POINTER :: func => NULL()
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                  argType=varopt%space, numArgs=2, numReturns=4, &
                  returnShape=[2, 2])
func => Rotation
CALL obj%SetMatrixFunctionPointer(func)

! Test 1: Get_ returns the callback value and shape
BLOCK
  REAL(DFP) :: val(2, 2), want(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%Get_(val=val, nrow=nrow, ncol=ncol, args=[1.0_DFP, 2.0_DFP])
  want = RESHAPE([1.0_DFP, 2.0_DFP, -2.0_DFP, 1.0_DFP], [2, 2])
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "Get_: callback shape")
  CALL OK(ALL(ABS(val - want) .LT. tol), "Get_: callback value")
END BLOCK

! Test 2: Get allocates the output and calls the callback
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:, :)
  REAL(DFP) :: want(2, 2)
  CALL obj%Get(val=val, args=[3.0_DFP, 0.0_DFP])
  want = RESHAPE([3.0_DFP, 0.0_DFP, 0.0_DFP, 3.0_DFP], [2, 2])
  CALL OK(ALL(SHAPE(val) .EQ. [2, 2]), "Get: allocated shape")
  CALL OK(ALL(ABS(val - want) .LT. tol), "Get: callback value")
END BLOCK

! Test 3: GetMatrixValue_ calls the callback once per column of args
BLOCK
  REAL(DFP) :: val(2, 2, 2), args(2, 2), want(2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3
  args(:, 1) = [1.0_DFP, 0.0_DFP]
  args(:, 2) = [0.0_DFP, 1.0_DFP]
  CALL obj%GetMatrixValue_(val, dim1, dim2, dim3, args)
  CALL OK(ALL([dim1, dim2, dim3] .EQ. [2, 2, 2]), &
          "GetMatrixValue_: batch dimensions")
  want = RESHAPE([0.0_DFP, 1.0_DFP, -1.0_DFP, 0.0_DFP], [2, 2])
  CALL OK(ALL(ABS(val(:, :, 2) - want) .LT. tol), &
          "GetMatrixValue_: second plane")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

!> The matrix [[a, -b], [b, a]] for args = [a, b]
SUBROUTINE Rotation(args, nargs, ans, nrow, ncol)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  nrow = 2
  ncol = 2
  ans(1, 1) = args(1)
  ans(2, 1) = args(2)
  ans(1, 2) = -args(2)
  ans(2, 2) = args(1)
END SUBROUTINE Rotation

END PROGRAM main
