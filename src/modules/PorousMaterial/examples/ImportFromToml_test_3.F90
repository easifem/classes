!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import porous materials from a toml table and a name list
!
! PorousMaterialImportFromToml(obj, table, materialNames, tsize)
! (obj_ImportFromToml2) reads one material per name in materialNames.
! Each name is a sub-table of table. obj must be allocated by the
! caller, with at least SIZE(materialNames) entries. The routine
! allocates obj(ii)%ptr when it is null.
!
! The test reads the table [kernel] of PorousMaterial.toml. It gets the
! names with PorousMaterialNamesFromToml, then allocates obj.
!
! The tests check:
!
! - tsize is the number of sub-tables found,
! - each pointer is allocated and has the name of its sub-table,
! - the property massDensity of each material.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterialDeallocate
USE PorousMaterial_Class, ONLY: PorousMaterialImportFromToml
USE PorousMaterial_Class, ONLY: PorousMaterialNamesFromToml
USE PorousMaterial_Class, ONLY: PorousMaterialPointer_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(String), ALLOCATABLE :: materialNames(:)
TYPE(PorousMaterialPointer_), ALLOCATABLE :: obj(:)
INTEGER(I4B) :: nnames, tsize

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename="./PorousMaterial.toml")
node => NULL()
CALL toml_get(table, "kernel", node)

CALL PorousMaterialNamesFromToml(table=node, materialNames=materialNames, &
                                 tsize=nnames)
ALLOCATE (obj(nnames))
CALL PorousMaterialImportFromToml(obj=obj, table=node, &
                                  materialNames=materialNames, &
                                  tsize=tsize)

! Test 1: tsize
BLOCK
  CALL OK(tsize .EQ. 2, "ImportFromToml2: tsize = 2")
END BLOCK

! Test 2: pointers and names
BLOCK
  CALL OK(ASSOCIATED(obj(1)%ptr) .AND. ASSOCIATED(obj(2)%ptr), &
          "ImportFromToml2: pointers allocated")
  CALL OK(HasLine(obj(1)%ptr, "name: sand"), "ImportFromToml2: name 1")
  CALL OK(HasLine(obj(2)%ptr, "name: clay"), "ImportFromToml2: name 2")
END BLOCK

! Test 3: material properties
BLOCK
  TYPE(UserFunction_), POINTER :: ptr
  REAL(DFP) :: val1, val2
  ptr => obj(1)%ptr%GetMaterialPointer("massDensity")
  CALL ptr%Get(val=val1)
  ptr => obj(2)%ptr%GetMaterialPointer("massDensity")
  CALL ptr%Get(val=val2)
  CALL OK(ABS(val1 - 2.0_DFP) .LT. tol, "ImportFromToml2: sand density")
  CALL OK(ABS(val2 - 1.5_DFP) .LT. tol, "ImportFromToml2: clay density")
  ptr => NULL()
END BLOCK

CALL PorousMaterialDeallocate(obj)
node => NULL()
DEALLOCATE (table)

CONTAINS

! Returns true if Display of mat writes a line equal to text
FUNCTION HasLine(mat, text) RESULT(ans)
  CLASS(PorousMaterial_), INTENT(INOUT) :: mat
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
