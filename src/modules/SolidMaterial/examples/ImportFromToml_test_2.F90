!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a vector of solid materials from a toml table
!
! SolidMaterialImportFromToml(obj, table, materialNames, tsize) is
! obj_ImportFromToml2. For each name in materialNames it reads the
! sub-table of that name into obj(ii)%ptr. It allocates obj(ii)%ptr
! if it is null. Then it sets the name of the material to the
! sub-table name.
!
! The usual steps are:
!
! 1. read the names with SolidMaterialNamesFromToml,
! 2. allocate obj with tsize entries,
! 3. call SolidMaterialImportFromToml.
!
! The table [kernel] of SolidMaterial.toml has "steel" (with a linear
! elastic model) and "rubber" (no model, name key "rubberName").

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialDeallocate
USE SolidMaterial_Class, ONLY: SolidMaterialImportFromToml
USE SolidMaterial_Class, ONLY: SolidMaterialNamesFromToml
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(String), ALLOCATABLE :: names(:)
TYPE(SolidMaterialPointer_), ALLOCATABLE :: obj(:)
INTEGER(I4B) :: tsize, stat

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename="./SolidMaterial.toml")
node => NULL()
CALL toml_get(table, "kernel", node, requested=.FALSE., stat=stat)

CALL SolidMaterialNamesFromToml(table=node, materialNames=names, &
                                tsize=tsize)
ALLOCATE (obj(tsize))
CALL SolidMaterialImportFromToml(obj=obj, table=node, &
                                 materialNames=names, tsize=tsize)

! Test 1: number of materials read
BLOCK
  CALL OK(tsize .EQ. 2, "ImportFromToml2: tsize = 2")
  CALL OK(ASSOCIATED(obj(1)%ptr) .AND. ASSOCIATED(obj(2)%ptr), &
          "ImportFromToml2: entries associated")
END BLOCK

! Test 2: the name is the sub-table name
BLOCK
  CALL OK(HasLine(obj(1)%ptr, "name: steel"), "ImportFromToml2: steel")
  CALL OK(HasLine(obj(2)%ptr, "name: rubber"), &
          "ImportFromToml2: rubber, not rubberName")
END BLOCK

! Test 3: properties and models
BLOCK
  TYPE(UserFunction_), POINTER :: func
  REAL(DFP) :: val
  func => obj(2)%ptr%GetMaterialPointer("massDensity")
  CALL func%Get(val=val)
  CALL OK(ABS(val - 1100.0_DFP) .LT. 1.0E-10_DFP, &
          "ImportFromToml2: rubber massDensity = 1100")
  CALL OK(ASSOCIATED(obj(1)%ptr%GetStressStrainModelPointer()), &
          "ImportFromToml2: steel has a model")
  CALL OK(.NOT. ASSOCIATED(obj(2)%ptr%GetStressStrainModelPointer()), &
          "ImportFromToml2: rubber has no model")
  func => NULL()
END BLOCK

CALL SolidMaterialDeallocate(obj)
node => NULL()
DEALLOCATE (table)
IF (ALLOCATED(names)) DEALLOCATE (names)

CONTAINS

! Returns true if Display of mat writes a line equal to text
FUNCTION HasLine(mat, text) RESULT(ans)
  CLASS(SolidMaterial_), INTENT(INOUT) :: mat
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: iunit, ios

  ans = .FALSE.
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL mat%Display(msg="material", unitNo=iunit)
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (line .EQ. text) ans = .TRUE.
  END DO readLoop
  CLOSE (iunit)
END FUNCTION HasLine

END PROGRAM main
