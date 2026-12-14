!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a list of Neumann boundary conditions from toml
!
! Imports the array `nbc` of NeumannBCImportFromToml_test_1.toml.
! It has two constant conditions: flux 1 on the bottom edge (two line
! elements) and flux 2 on the right edge (one line element) of
! square_3x2.h5.
!
! After each condition is read, the routine calls
! SetElemToLocalBoundary, so the map from boundary elements to
! (local cell, local face) is ready after the import.
!
! The tests check that:
!
! - the file version gives two conditions of type NeumannBC_,
! - each condition has the value and the nodal value type of its table,
! - the element-to-face map has two entries for the bottom edge and one
!   for the right edge,
! - the right edge is face 2 of cell 2, the bottom edge is face 1 of
!   its cells,
! - the table version fills a list that is allocated before the call,
! - a missing array gives a list of size zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE NeumannBC_Class, ONLY: NeumannBC_
USE NeumannBC_Class, ONLY: NeumannBCDeallocate
USE NeumannBC_Class, ONLY: NeumannBCImportFromToml
USE NeumannBC_Class, ONLY: NeumannBCPointer_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "NeumannBCImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: values(2) = [1.0_DFP, 2.0_DFP]
TYPE(FEDomain_), TARGET :: dom
TYPE(NeumannBCPointer_), ALLOCATABLE :: nbc(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

! Import from the file; nbc is not allocated, so it gets size two
CALL NeumannBCImportFromToml(obj=nbc, dom=dom, tomlName="nbc", &
                             filename=tomlFileName)

! Test 1: two conditions of type NeumannBC_
BLOCK
  CALL OK(IsNeumannList(nbc), "file: two NeumannBC_ imported")
END BLOCK

! Test 2: value, idof and nodal value type of each condition
BLOCK
  CALL OK(HasValues(nbc), "file: value, idof and nodalValueType")
END BLOCK

! Test 3: the element-to-face map is set by the import
BLOCK
  CALL OK(nbc(1)%ptr%IsElemToFaceInitiated() .AND. &
          nbc(2)%ptr%IsElemToFaceInitiated(), "file: elemToFace set")
  CALL OK(nbc(1)%ptr%GetTotalElemToFace() .EQ. 2, &
          "file: bottom edge has two faces")
  CALL OK(nbc(2)%ptr%GetTotalElemToFace() .EQ. 1, &
          "file: right edge has one face")
END BLOCK

! Test 4: local cell and local face of the boundary elements
BLOCK
  INTEGER(I4B) :: cellNum, faceNum, ii
  LOGICAL(LGT) :: isok

  CALL nbc(2)%ptr%GetElemToFace(indx=1_I4B, localCellNumber=cellNum, &
                                localFaceNumber=faceNum)
  CALL OK((cellNum .EQ. 2) .AND. (faceNum .EQ. 2), &
          "file: right edge is face 2 of cell 2")

  isok = .TRUE.
  DO ii = 1, 2
    CALL nbc(1)%ptr%GetElemToFace(indx=ii, localCellNumber=cellNum, &
                                  localFaceNumber=faceNum)
    isok = isok .AND. (faceNum .EQ. 1)
  END DO
  CALL OK(isok, "file: bottom edge is face 1 of its cells")
END BLOCK

CALL NeumannBCDeallocate(nbc)

! Test 5: the table version fills a list allocated before the call
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  CALL GetValue(table=table, filename=tomlFileName)
  ALLOCATE (nbc(2))
  CALL NeumannBCImportFromToml(obj=nbc, table=table, dom=dom, &
                               tomlName="nbc")
  CALL OK(IsNeumannList(nbc) .AND. HasValues(nbc), &
          "table: preallocated list")
  CALL NeumannBCDeallocate(nbc)
  DEALLOCATE (table)
END BLOCK

! Test 6: a missing array gives a list of size zero
BLOCK
  CALL NeumannBCImportFromToml(obj=nbc, dom=dom, tomlName="missingNBC", &
                               filename=tomlFileName)
  CALL OK(SIZE(nbc) .EQ. 0, "missing array")
  CALL NeumannBCDeallocate(nbc)
END BLOCK

CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                              IsNeumannList
!----------------------------------------------------------------------------

! True if the list has two associated entries of type NeumannBC_
FUNCTION IsNeumannList(bc) RESULT(ans)
  TYPE(NeumannBCPointer_), INTENT(IN) :: bc(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii

  ans = SIZE(bc) .EQ. 2
  DO ii = 1, SIZE(bc)
    ans = ans .AND. ASSOCIATED(bc(ii)%ptr)
    IF (.NOT. ans) RETURN
    SELECT TYPE (ptr => bc(ii)%ptr)
    TYPE IS (NeumannBC_)
    CLASS DEFAULT
      ans = .FALSE.
    END SELECT
  END DO
END FUNCTION IsNeumannList

!----------------------------------------------------------------------------
!                                                                  HasValues
!----------------------------------------------------------------------------

! True if each entry is constant and has the value of its table
FUNCTION HasValues(bc) RESULT(ans)
  TYPE(NeumannBCPointer_), INTENT(IN) :: bc(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii, idof, nodalValueType

  ans = SIZE(bc) .EQ. 2
  DO ii = 1, SIZE(bc)
    CALL bc(ii)%ptr%GetParam(idof=idof, nodalValueType=nodalValueType)
    ans = ans .AND. (idof .EQ. 1) &
          .AND. (nodalValueType .EQ. TypeFieldOpt%constant) &
          .AND. (ABS(bc(ii)%ptr%GetConstantNodalValue() - values(ii)) &
                 .LT. tol)
  END DO
END FUNCTION HasValues

END PROGRAM main
