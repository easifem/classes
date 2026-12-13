!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a list of constant Neumann conditions from toml
!
! Imports the array `cnbc` of ConstNeumannBCImportFromToml_test_1.toml.
! Its entries have no `nodalValueType`: flux 4 on the bottom edge and
! flux 5 on the right edge of square_3x2.h5.
! The result is a list of NeumannBCPointer_ whose entries are
! ConstNeumannBC_. Each entry is read by the overriding
! ImportFromToml1 of ConstNeumannBC_ (obj_ImportConstBCFromToml).
!
! The tests check that:
!
! - the file version gives two conditions of type ConstNeumannBC_,
! - each condition is constant and has the value of its table,
! - the element-to-face map has two entries for the bottom edge and one
!   for the right edge,
! - the table version gives the same list,
! - a missing array gives a list of size zero,
! - the type-bound ImportFromToml of one ConstNeumannBC_ reads a table
!   without nodalValueType.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ConstNeumannBC_Class, ONLY: ConstNeumannBC_
USE ConstNeumannBC_Class, ONLY: ConstNeumannBCImportFromToml
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE NeumannBC_Class, ONLY: NeumannBCDeallocate
USE NeumannBC_Class, ONLY: NeumannBCPointer_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_array
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "ConstNeumannBCImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: values(2) = [4.0_DFP, 5.0_DFP]
TYPE(FEDomain_), TARGET :: dom
TYPE(NeumannBCPointer_), ALLOCATABLE :: nbc(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

CALL ConstNeumannBCImportFromToml(obj=nbc, dom=dom, tomlName="cnbc", &
                                  filename=tomlFileName)

! Test 1: two conditions of type ConstNeumannBC_
BLOCK
  CALL OK(IsConstList(nbc), "file: two ConstNeumannBC_ imported")
END BLOCK

! Test 2: constant nodal value type and the value of each table
BLOCK
  CALL OK(HasValues(nbc), "file: nodalValueType and value")
END BLOCK

! Test 3: the element-to-face map is set by the import
BLOCK
  CALL OK(nbc(1)%ptr%GetTotalElemToFace() .EQ. 2, &
          "file: bottom edge has two faces")
  CALL OK(nbc(2)%ptr%GetTotalElemToFace() .EQ. 1, &
          "file: right edge has one face")
END BLOCK

CALL NeumannBCDeallocate(nbc)

! Test 4: the table version gives the same list
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  CALL GetValue(table=table, filename=tomlFileName)
  CALL ConstNeumannBCImportFromToml(obj=nbc, table=table, dom=dom, &
                                    tomlName="cnbc")
  CALL OK(IsConstList(nbc) .AND. HasValues(nbc), "table: same list")
  CALL NeumannBCDeallocate(nbc)
  DEALLOCATE (table)
END BLOCK

! Test 5: a missing array gives a list of size zero
BLOCK
  CALL ConstNeumannBCImportFromToml(obj=nbc, dom=dom, &
                                    tomlName="missingNBC", &
                                    filename=tomlFileName)
  CALL OK(SIZE(nbc) .EQ. 0, "missing array")
  CALL NeumannBCDeallocate(nbc)
END BLOCK

! Test 6: type-bound ImportFromToml of one ConstNeumannBC_
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_array), POINTER :: array
  TYPE(toml_table), POINTER :: node
  TYPE(ConstNeumannBC_) :: bc
  INTEGER(I4B) :: idof, nodalValueType

  CALL GetValue(table=table, filename=tomlFileName)
  array => NULL()
  CALL toml_get(table, "cnbc", array)
  node => NULL()
  CALL toml_get(array, 2, node)
  CALL bc%ImportFromToml(table=node, dom=dom)
  CALL bc%GetParam(idof=idof, nodalValueType=nodalValueType)
  CALL OK(bc%IsInitiated() .AND. &
          (nodalValueType .EQ. TypeFieldOpt%constant) .AND. &
          (ABS(bc%GetConstantNodalValue() - 5.0_DFP) .LT. tol), &
          "type-bound: constant condition with value 5")
  CALL bc%DEALLOCATE()
  node => NULL()
  array => NULL()
  DEALLOCATE (table)
END BLOCK

CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                IsConstList
!----------------------------------------------------------------------------

! True if the list has two associated entries of type ConstNeumannBC_
FUNCTION IsConstList(bc) RESULT(ans)
  TYPE(NeumannBCPointer_), INTENT(IN) :: bc(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii

  ans = SIZE(bc) .EQ. 2
  DO ii = 1, SIZE(bc)
    ans = ans .AND. ASSOCIATED(bc(ii)%ptr)
    IF (.NOT. ans) RETURN
    SELECT TYPE (ptr => bc(ii)%ptr)
    TYPE IS (ConstNeumannBC_)
    CLASS DEFAULT
      ans = .FALSE.
    END SELECT
  END DO
END FUNCTION IsConstList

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
