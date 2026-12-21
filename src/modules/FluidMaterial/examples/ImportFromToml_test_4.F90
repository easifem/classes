!> author: Shion Shimizu
! date: 2026-12-21
! summary: A material name without its sub-table is a user error
!
! FluidMaterialImportFromToml (obj_ImportFromToml2) reads one sub-table
! for each name in materialNames. When all are found, tsize is
! SIZE(materialNames).
!
! A name without a sub-table is a user error. A debug build raises one
! error and returns: tsize is the number of materials read before the
! missing one. A release build does not check it, so the test runs that
! case only in a debug build.
!
! The table [fluids] of FluidMaterial_test.toml has "fluid1" and
! "fluid2".

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
#endif
USE FluidMaterial_Class, ONLY: FluidMaterialDeallocate
USE FluidMaterial_Class, ONLY: FluidMaterialImportFromToml
USE FluidMaterial_Class, ONLY: FluidMaterialPointer_
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(String) :: names(2)
TYPE(FluidMaterialPointer_), ALLOCATABLE :: obj(:)
INTEGER(I4B) :: tsize, stat
#ifdef DEBUG_VER
INTEGER(I4B) :: nerr
#endif

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename="./FluidMaterial_test.toml")
node => NULL()
CALL toml_get(table, "fluids", node, requested=.FALSE., stat=stat)

! Test 1: all names are found, tsize is SIZE(materialNames)
names(1) = "fluid1"
names(2) = "fluid2"
ALLOCATE (obj(2))
CALL FluidMaterialImportFromToml(obj=obj, table=node, &
                                 materialNames=names, tsize=tsize)
CALL OK(tsize .EQ. 2, "all found: tsize = 2")
CALL FluidMaterialDeallocate(obj)

#ifdef DEBUG_VER
! Test 2: the second name has no sub-table
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
names(2) = "missing"
ALLOCATE (obj(2))
CALL FluidMaterialImportFromToml(obj=obj, table=node, &
                                 materialNames=names, tsize=tsize)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "missing table: one error")
CALL OK(tsize .EQ. 1, "missing table: tsize = 1")
CALL OK(ASSOCIATED(obj(1)%ptr), "missing table: fluid1 is read")
CALL FluidMaterialDeallocate(obj)
CALL e%SetStopOnError(math%yes)
#endif

node => NULL()
DEALLOCATE (table)

END PROGRAM main
