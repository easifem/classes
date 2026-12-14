!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Get the row and column FEDOF pointers of a matrix field
!
! The pointers are set with AbstractMatrixFieldSetFEDOF on a matrix
! field that is not initiated. The FEDOF objects are not initiated
! either, because only the pointers are compared.
!
! The test checks that:
!
! - GetRowFEDOFPointer() and GetColFEDOFPointer() return rowFedof and
!   colFedof,
! - with indx they return rowFedofs(indx)%ptr and colFedofs(indx)%ptr
!   when the arrays are allocated, and rowFedof and colFedof otherwise,
! - with indx=[1] they return a copy of the arrays, of size zero when
!   the arrays are not allocated.

PROGRAM main
USE AbstractMatrixField_Class, ONLY: AbstractMatrixFieldSetFEDOF
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE MatrixField_Class, ONLY: MatrixField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MatrixField_) :: obj
TYPE(FEDOF_), TARGET :: fedofA, fedofB, fedofC
TYPE(FEDOFPointer_), ALLOCATABLE :: rowPtrs(:), colPtrs(:), ans(:)
CLASS(FEDOF_), POINTER :: fedofPtr

CALL e%SetQuietMode(math%yes)

ALLOCATE (rowPtrs(2), colPtrs(2))
rowPtrs(1)%ptr => fedofA
rowPtrs(2)%ptr => fedofB
colPtrs(1)%ptr => fedofC
colPtrs(2)%ptr => fedofA

! Test 1: only single pointers, indx is ignored
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofA, &
                                   colFedof=fedofB)
  fedofPtr => obj%GetRowFEDOFPointer()
  CALL OK(ASSOCIATED(fedofPtr, fedofA), "single: GetRowFEDOFPointer()")
  fedofPtr => obj%GetColFEDOFPointer()
  CALL OK(ASSOCIATED(fedofPtr, fedofB), "single: GetColFEDOFPointer()")
  fedofPtr => obj%GetRowFEDOFPointer(indx=2)
  CALL OK(ASSOCIATED(fedofPtr, fedofA), "single: GetRowFEDOFPointer(2)")
  fedofPtr => obj%GetColFEDOFPointer(indx=2)
  CALL OK(ASSOCIATED(fedofPtr, fedofB), "single: GetColFEDOFPointer(2)")
END BLOCK

! Test 2: arrays not allocated, the copy has size zero
BLOCK
  ans = obj%GetRowFEDOFPointer(indx=[1])
  CALL OK(SIZE(ans) .EQ. 0, "single: SIZE(GetRowFEDOFPointer([1]))")
  ans = obj%GetColFEDOFPointer(indx=[1])
  CALL OK(SIZE(ans) .EQ. 0, "single: SIZE(GetColFEDOFPointer([1]))")
END BLOCK

! Test 3: one FEDOF per physical variable
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofA, &
                                   colFedof=fedofC, rowFedofs=rowPtrs, &
                                   colFedofs=colPtrs)
  fedofPtr => obj%GetRowFEDOFPointer(indx=2)
  CALL OK(ASSOCIATED(fedofPtr, fedofB), "multi: GetRowFEDOFPointer(2)")
  fedofPtr => obj%GetColFEDOFPointer(indx=1)
  CALL OK(ASSOCIATED(fedofPtr, fedofC), "multi: GetColFEDOFPointer(1)")
  fedofPtr => obj%GetColFEDOFPointer(indx=2)
  CALL OK(ASSOCIATED(fedofPtr, fedofA), "multi: GetColFEDOFPointer(2)")
  fedofPtr => obj%GetColFEDOFPointer()
  CALL OK(ASSOCIATED(fedofPtr, fedofC), "multi: GetColFEDOFPointer()")
END BLOCK

! Test 4: copy of all pointers
BLOCK
  ans = obj%GetRowFEDOFPointer(indx=[1])
  CALL OK(SIZE(ans) .EQ. 2, "multi: SIZE(GetRowFEDOFPointer([1]))")
  CALL OK(ASSOCIATED(ans(1)%ptr, fedofA) .AND. &
          ASSOCIATED(ans(2)%ptr, fedofB), "multi: row copy")
  ans = obj%GetColFEDOFPointer(indx=[1])
  CALL OK(SIZE(ans) .EQ. 2, "multi: SIZE(GetColFEDOFPointer([1]))")
  CALL OK(ASSOCIATED(ans(1)%ptr, fedofC) .AND. &
          ASSOCIATED(ans(2)%ptr, fedofA), "multi: column copy")
END BLOCK

! Test 5: square matrix, the column pointers equal the row pointers
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofA, &
                                   rowFedofs=rowPtrs)
  fedofPtr => obj%GetColFEDOFPointer()
  CALL OK(ASSOCIATED(fedofPtr, fedofA), "square: GetColFEDOFPointer()")
  fedofPtr => obj%GetColFEDOFPointer(indx=2)
  CALL OK(ASSOCIATED(fedofPtr, fedofB), "square: GetColFEDOFPointer(2)")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (rowPtrs, colPtrs)
IF (ALLOCATED(ans)) DEALLOCATE (ans)
END PROGRAM main
