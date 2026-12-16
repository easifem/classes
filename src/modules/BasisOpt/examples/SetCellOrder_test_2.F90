!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: SetCellOrder with fewer orders than tCell keeps the other orders

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: cell(3), tsize, buffer(3)

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B)

! Only buffer(1:2) is passed below. The value 99 comes after it in memory,
! so it shows up in the result if the routine reads past the argument.
buffer = [2_I4B, 3_I4B, 99_I4B]

! Test 1: the third order keeps its default value, zero
BLOCK
  CALL obj%SetCellOrder(cellOrder=buffer(1:2), tCell=3_I4B)
  CALL obj%GetCellOrder(ans=cell, tsize=tsize)
  CALL OK(tsize .EQ. 3_I4B, "default: tsize")
  CALL OK(ALL(cell .EQ. [2_I4B, 3_I4B, 0_I4B]), "default: values")
END BLOCK

! Test 2: the third order keeps the value of an earlier call
BLOCK
  CALL obj%SetCellOrder(cellOrder=[5_I4B, 6_I4B, 7_I4B], tCell=3_I4B)
  CALL obj%SetCellOrder(cellOrder=buffer(1:2), tCell=3_I4B)
  CALL obj%GetCellOrder(ans=cell, tsize=tsize)
  CALL OK(ALL(cell .EQ. [2_I4B, 3_I4B, 7_I4B]), "earlier call: values")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
