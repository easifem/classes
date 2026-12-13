!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import several fluid materials from a toml table
!
! FluidMaterialImportFromToml (obj_ImportFromToml2) reads one
! material for each name in materialNames. Each name is the key of a
! sub-table. Empty entries of obj are allocated. The name of each
! material is set to its entry of materialNames, which replaces the
! name key of the sub-table.
!
! The usual steps are:
!
! 1. FluidMaterialNamesFromToml gives materialNames and tsize,
! 2. allocate obj with tsize entries,
! 3. call FluidMaterialImportFromToml.
!
! The tests check:
!
! - tsize is the number of materials read,
! - each entry is allocated and has the properties of its table,
! - the material name comes from materialNames.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE FluidMaterial_Class, ONLY: FluidMaterialDeallocate
USE FluidMaterial_Class, ONLY: FluidMaterialImportFromToml
USE FluidMaterial_Class, ONLY: FluidMaterialNamesFromToml
USE FluidMaterial_Class, ONLY: FluidMaterialPointer_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(String), ALLOCATABLE :: materialNames(:)
TYPE(FluidMaterialPointer_), ALLOCATABLE :: obj(:)
INTEGER(I4B) :: origin, stat, tsize

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename="./FluidMaterial_test.toml")
node => NULL()
CALL toml_get(table, "fluids", node, origin=origin, &
              requested=.FALSE., stat=stat)

CALL FluidMaterialNamesFromToml(table=node, materialNames=materialNames, &
                                tsize=tsize)
ALLOCATE (obj(tsize))
CALL FluidMaterialImportFromToml(obj=obj, table=node, &
                                 materialNames=materialNames, tsize=tsize)

! Test 1: all materials are read
BLOCK
  CALL OK(tsize .EQ. 2, "ImportFromToml2: tsize is 2")
  CALL OK(ASSOCIATED(obj(1)%ptr), "ImportFromToml2: obj(1) allocated")
  CALL OK(ASSOCIATED(obj(2)%ptr), "ImportFromToml2: obj(2) allocated")
END BLOCK

! Test 2: properties of each table
BLOCK
  CALL OK(obj(1)%ptr%IsMaterialPresent("massDensity"), &
          "ImportFromToml2: fluid1 has massDensity")
  CALL OK(.NOT. obj(1)%ptr%IsMaterialPresent("viscosity"), &
          "ImportFromToml2: fluid1 has no viscosity")
  CALL OK(obj(2)%ptr%IsMaterialPresent("viscosity"), &
          "ImportFromToml2: fluid2 has viscosity")
END BLOCK

! Test 3: the name comes from materialNames
BLOCK
  CALL OK(HasNameLine(obj(1)%ptr, "name: fluid1"), &
          "ImportFromToml2: name of obj(1) is fluid1")
  CALL OK(HasNameLine(obj(2)%ptr, "name: fluid2"), &
          "ImportFromToml2: name of obj(2) is fluid2")
END BLOCK

node => NULL()
DEALLOCATE (table)
CALL FluidMaterialDeallocate(obj)

CONTAINS

! Displays mat to a scratch file; true if one line equals text
FUNCTION HasNameLine(mat, text) RESULT(ans)
  CLASS(FluidMaterial_), INTENT(INOUT) :: mat
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: iunit, ios

  ans = .FALSE.
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL mat%Display(msg="fluid", unitNo=iunit)
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (line .EQ. text) ans = .TRUE.
  END DO readLoop
  CLOSE (iunit)
END FUNCTION HasNameLine

END PROGRAM main
