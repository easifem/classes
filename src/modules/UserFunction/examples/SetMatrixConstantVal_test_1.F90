!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Evaluate a constant matrix function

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
REAL(DFP) :: want(2, 3)
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

want = RESHAPE([11.0_DFP, 21.0_DFP, 12.0_DFP, 22.0_DFP, &
                13.0_DFP, 23.0_DFP], [2, 3])

CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                  argType=varopt%constant, numReturns=6, &
                  returnShape=[2, 3])
CALL obj%SetMatrixConstantVal(want)

! Test 1: Get allocates the output to returnShape
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:, :)
  CALL obj%Get(val=val)
  CALL OK(ALL(SHAPE(val) .EQ. [2, 3]), "Get: allocated shape (2, 3)")
  CALL OK(ALL(ABS(val - want) .LT. tol), "Get: constant matrix")
END BLOCK

! Test 2: Get resizes an output with the wrong shape
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:, :)
  ALLOCATE (val(5, 5))
  CALL obj%Get(val=val)
  CALL OK(ALL(SHAPE(val) .EQ. [2, 3]), "Get: output resized")
END BLOCK

! Test 3: Get_ writes the leading block of a larger buffer
BLOCK
  REAL(DFP) :: val(3, 4)
  INTEGER(I4B) :: nrow, ncol
  val = -1.0_DFP
  CALL obj%Get_(val=val, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "Get_: nrow and ncol")
  CALL OK(ALL(ABS(val(1:2, 1:3) - want) .LT. tol), "Get_: leading block")
  CALL OK(ALL(val(3, :) .EQ. -1.0_DFP), "Get_: extra row untouched")
  CALL OK(ALL(val(:, 4) .EQ. -1.0_DFP), "Get_: extra column untouched")
END BLOCK

! Test 4: GetMatrixValue_ fills one plane per argument column
BLOCK
  REAL(DFP) :: val(2, 3, 4), args(0, 4)
  INTEGER(I4B) :: dim1, dim2, dim3, ii
  LOGICAL :: isok
  CALL obj%GetMatrixValue_(val, dim1, dim2, dim3, args)
  CALL OK(ALL([dim1, dim2, dim3] .EQ. [2, 3, 4]), &
          "GetMatrixValue_: batch dimensions")
  isok = .TRUE.
  DO ii = 1, 4
    isok = isok .AND. ALL(ABS(val(:, :, ii) - want) .LT. tol)
  END DO
  CALL OK(isok, "GetMatrixValue_: every plane holds the constant")
END BLOCK

! Test 5: a second SetMatrixConstantVal replaces the value
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:, :)
  REAL(DFP) :: want2(2, 3)
  want2 = 2.0_DFP * want
  CALL obj%SetMatrixConstantVal(want2)
  CALL obj%Get(val=val)
  CALL OK(ALL(ABS(val - want2) .LT. tol), &
          "SetMatrixConstantVal: value replaced")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
