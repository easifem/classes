!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetCellOrder stores orders, broadcasts a scalar, clears the flag

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: cell(3), tsize
LOGICAL(LGT) :: isCellOrder

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B)

! Test 1: two explicit values
BLOCK
  CALL obj%SetCellOrder(cellOrder=[4_I4B, 5_I4B], tCell=2_I4B)
  CALL obj%GetCellOrder(ans=cell, tsize=tsize)
  CALL obj%GetParam(isCellOrder=isCellOrder)
  CALL OK(tsize .EQ. 2_I4B, "explicit: tsize")
  CALL OK(ALL(cell(1:2) .EQ. [4_I4B, 5_I4B]), "explicit: values")
  CALL OK(isCellOrder, "explicit: flag set")
END BLOCK

! Test 2: one value broadcasts over tCell entries
BLOCK
  CALL obj%SetCellOrder(cellOrder=[3_I4B], tCell=2_I4B)
  CALL obj%GetCellOrder(ans=cell, tsize=tsize)
  CALL OK(ALL(cell(1:2) .EQ. 3_I4B), "broadcast")
END BLOCK

! Test 3: no cellOrder clears the flag and keeps the values
BLOCK
  CALL obj%SetCellOrder()
  CALL obj%GetParam(isCellOrder=isCellOrder)
  CALL obj%GetCellOrder(ans=cell, tsize=tsize)
  CALL OK(.NOT. isCellOrder, "absent: flag cleared")
  CALL OK(ALL(cell(1:2) .EQ. 3_I4B), "absent: values kept")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
