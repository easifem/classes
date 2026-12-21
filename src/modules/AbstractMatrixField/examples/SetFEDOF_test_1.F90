!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set the row and column FEDOF pointers of a matrix field
!
! AbstractMatrixFieldSetFEDOF only sets pointers, so the matrix field
! and the FEDOF objects need not be initiated. The FEDOF objects are
! declared with TARGET, so the pointers stay valid after the call.
!
! The test checks that:
!
! - an absent column argument takes the row value (square matrix),
! - a present column argument is used as given,
! - a second call first nullifies the old pointers,
! - an unallocated array or a disassociated pointer counts as absent,
! - the FEDOF objects are not copied,
! - the arguments can be the arrays of the matrix field itself.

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
TYPE(FEDOF_), TARGET :: fedofA, fedofB, geoA, geoB
TYPE(FEDOFPointer_), ALLOCATABLE :: rowPtrs(:), colPtrs(:), emptyPtrs(:)
CLASS(FEDOF_), POINTER :: nullPtr

CALL e%SetQuietMode(math%yes)
nullPtr => NULL()

ALLOCATE (rowPtrs(2), colPtrs(2))
rowPtrs(1)%ptr => fedofA
rowPtrs(2)%ptr => fedofB
colPtrs(1)%ptr => fedofB
colPtrs(2)%ptr => fedofA

! Test 1: only row arguments, the columns take the row values
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofA, &
                                   rowGeoFedof=geoA, rowFedofs=rowPtrs)
  CALL OK(ASSOCIATED(obj%rowFedof, fedofA), "square: rowFedof")
  CALL OK(ASSOCIATED(obj%colFedof, fedofA), "square: colFedof")
  CALL OK(ASSOCIATED(obj%rowGeoFedof, geoA), "square: rowGeoFedof")
  CALL OK(ASSOCIATED(obj%colGeoFedof, geoA), "square: colGeoFedof")
  CALL OK(SIZE(obj%colFedofs) .EQ. 2, "square: SIZE(colFedofs)")
  CALL OK(ASSOCIATED(obj%colFedofs(1)%ptr, fedofA) .AND. &
          ASSOCIATED(obj%colFedofs(2)%ptr, fedofB), &
          "square: colFedofs = rowFedofs")
  CALL OK(.NOT. ALLOCATED(obj%rowGeoFedofs), &
          "square: rowGeoFedofs not allocated")
  CALL OK(.NOT. ALLOCATED(obj%colGeoFedofs), &
          "square: colGeoFedofs not allocated")
END BLOCK

! Test 2: rectangular matrix, the column arguments are used
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofA, &
                                   rowGeoFedof=geoA, colFedof=fedofB, &
                                   colGeoFedof=geoB, rowFedofs=rowPtrs, &
                                   colFedofs=colPtrs)
  CALL OK(ASSOCIATED(obj%rowFedof, fedofA), "rect: rowFedof")
  CALL OK(ASSOCIATED(obj%colFedof, fedofB), "rect: colFedof")
  CALL OK(ASSOCIATED(obj%colGeoFedof, geoB), "rect: colGeoFedof")
  CALL OK(ASSOCIATED(obj%colFedofs(1)%ptr, fedofB) .AND. &
          ASSOCIATED(obj%colFedofs(2)%ptr, fedofA), "rect: colFedofs")
END BLOCK

! Test 3: a second call nullifies the old pointers first
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofB)
  CALL OK(ASSOCIATED(obj%rowFedof, fedofB), "reset: rowFedof")
  CALL OK(ASSOCIATED(obj%colFedof, fedofB), "reset: colFedof")
  CALL OK(.NOT. ASSOCIATED(obj%rowGeoFedof), "reset: rowGeoFedof")
  CALL OK(.NOT. ASSOCIATED(obj%colGeoFedof), "reset: colGeoFedof")
  CALL OK(.NOT. ALLOCATED(obj%rowFedofs), "reset: rowFedofs")
  CALL OK(.NOT. ALLOCATED(obj%colFedofs), "reset: colFedofs")
END BLOCK

! Test 4: unallocated array and disassociated pointer count as absent
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=nullPtr, &
                                   rowFedofs=emptyPtrs)
  CALL OK(.NOT. ASSOCIATED(obj%rowFedof), "absent: rowFedof")
  CALL OK(.NOT. ASSOCIATED(obj%colFedof), "absent: colFedof")
  CALL OK(.NOT. ALLOCATED(obj%rowFedofs), "absent: rowFedofs")
  CALL OK(.NOT. ALLOCATED(obj%colFedofs), "absent: colFedofs")
END BLOCK

! Test 5: the argument arrays are not changed, FEDOFs are not copied
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedofs=rowPtrs)
  CALL OK(ASSOCIATED(rowPtrs(1)%ptr, fedofA) .AND. &
          ASSOCIATED(rowPtrs(2)%ptr, fedofB), "no copy: rowPtrs kept")
  CALL OK(ASSOCIATED(obj%rowFedofs(1)%ptr, rowPtrs(1)%ptr), &
          "no copy: same target")
END BLOCK

! Test 6: keep the rows of obj and change only the columns
BLOCK
  CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofA, &
                                   rowFedofs=rowPtrs, rowGeoFedofs=rowPtrs)
  CALL AbstractMatrixFieldSetFEDOF( &
    obj=obj, rowFedof=obj%rowFedof, rowFedofs=obj%rowFedofs, &
    rowGeoFedofs=obj%rowGeoFedofs, colFedof=fedofB, colFedofs=colPtrs)
  CALL OK(ASSOCIATED(obj%rowFedof, fedofA), "own arrays: rowFedof")
  CALL OK(ASSOCIATED(obj%colFedof, fedofB), "own arrays: colFedof")
  CALL OK(SIZE(obj%rowFedofs) .EQ. 2, "own arrays: SIZE(rowFedofs)")
  CALL OK(ASSOCIATED(obj%rowFedofs(1)%ptr, fedofA) .AND. &
          ASSOCIATED(obj%rowFedofs(2)%ptr, fedofB), &
          "own arrays: rowFedofs are kept")
  CALL OK(ASSOCIATED(obj%colFedofs(1)%ptr, fedofB) .AND. &
          ASSOCIATED(obj%colFedofs(2)%ptr, fedofA), &
          "own arrays: colFedofs are changed")
  CALL OK(ASSOCIATED(obj%rowGeoFedofs(2)%ptr, fedofB) .AND. &
          ASSOCIATED(obj%colGeoFedofs(2)%ptr, fedofB), &
          "own arrays: geometric FEDOFs")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (rowPtrs, colPtrs)
END PROGRAM main
