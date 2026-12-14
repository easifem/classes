!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Deallocate the data of an abstract matrix field
!
! AbstractMatrixFieldDeallocate is the routine that child classes call
! from their own DEALLOCATE. The test sets the FEDOF pointers, the
! preconditioner flag and the workspace tempVec of a matrix field that
! is not initiated, and checks that AbstractMatrixFieldDeallocate:
!
! - sets isPmatInitiated to false,
! - nullifies the row and column FEDOF pointers,
! - keeps the FEDOF objects and the caller's pointer arrays,
! - frees tempVec and clears isTempVecInUse.

PROGRAM main
USE AbstractMatrixField_Class, ONLY: AbstractMatrixFieldDeallocate
USE AbstractMatrixField_Class, ONLY: AbstractMatrixFieldSetFEDOF
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE MatrixField_Class, ONLY: MatrixField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MatrixField_) :: obj
TYPE(FEDOF_), TARGET :: fedofA, fedofB, geoA
TYPE(FEDOFPointer_), ALLOCATABLE :: rowPtrs(:)

CALL e%SetQuietMode(math%yes)

ALLOCATE (rowPtrs(2))
rowPtrs(1)%ptr => fedofA
rowPtrs(2)%ptr => fedofB

CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofA, &
                                 rowGeoFedof=geoA, colFedof=fedofB, &
                                 rowFedofs=rowPtrs, rowGeoFedofs=rowPtrs)
obj%isPmatInitiated = math%yes
ALLOCATE (obj%tempVec(10))
obj%isTempVecInUse = math%yes

CALL AbstractMatrixFieldDeallocate(obj)

! Test 1: preconditioner flag
BLOCK
  CALL OK(.NOT. obj%isPmatInitiated, "isPmatInitiated")
END BLOCK

! Test 2: single FEDOF pointers are nullified
BLOCK
  CALL OK(.NOT. ASSOCIATED(obj%rowFedof), "rowFedof")
  CALL OK(.NOT. ASSOCIATED(obj%colFedof), "colFedof")
  CALL OK(.NOT. ASSOCIATED(obj%rowGeoFedof), "rowGeoFedof")
  CALL OK(.NOT. ASSOCIATED(obj%colGeoFedof), "colGeoFedof")
END BLOCK

! Test 3: FEDOF pointer arrays are deallocated
BLOCK
  CALL OK(.NOT. ALLOCATED(obj%rowFedofs), "rowFedofs")
  CALL OK(.NOT. ALLOCATED(obj%colFedofs), "colFedofs")
  CALL OK(.NOT. ALLOCATED(obj%rowGeoFedofs), "rowGeoFedofs")
  CALL OK(.NOT. ALLOCATED(obj%colGeoFedofs), "colGeoFedofs")
END BLOCK

! Test 4: the caller's pointers still point to the FEDOF objects
BLOCK
  CALL OK(ASSOCIATED(rowPtrs(1)%ptr, fedofA) .AND. &
          ASSOCIATED(rowPtrs(2)%ptr, fedofB), "FEDOF objects kept")
END BLOCK

! Test 5: workspace
BLOCK
  CALL OK(.NOT. ALLOCATED(obj%tempVec), "tempVec")
  CALL OK(.NOT. obj%isTempVecInUse, "isTempVecInUse")
END BLOCK

! Test 6: a second call on a deallocated field is safe
BLOCK
  CALL AbstractMatrixFieldDeallocate(obj)
  CALL OK(.NOT. ASSOCIATED(obj%rowFedof), "second call: rowFedof")
END BLOCK

DEALLOCATE (rowPtrs)
END PROGRAM main
