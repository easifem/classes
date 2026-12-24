!> author: Shion Shimizu
! date: 2026-12-24
! summary: The thickness and isPlaneStrain of each solid table
!
! SolidMaterialImportFromToml gives the keys `thickness` and
! `isPlaneStrain` of each solid table in the optional arrays of the same
! names. On entry the arrays hold the defaults of the kernel. A table
! without a key keeps its default.
!
! The table [kernel] of ImportFromToml_test_6.toml has "soil", without
! the keys, and "wall", with isPlaneStrain = false and thickness = 0.2.
PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SolidMaterial_Class, ONLY: SolidMaterialDeallocate
USE SolidMaterial_Class, ONLY: SolidMaterialImportFromToml
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "./ImportFromToml_test_6.toml"
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(String) :: names(2)
TYPE(SolidMaterialPointer_), ALLOCATABLE :: obj(:)
REAL(DFP) :: thickness(2)
LOGICAL(LGT) :: isPlaneStrain(2)
INTEGER(I4B) :: tsize, stat

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename=tomlFileName)
node => NULL()
CALL toml_get(table, "kernel", node, requested=.FALSE., stat=stat)
names(1) = "soil"
names(2) = "wall"

! Test 1: defaults 1 and plane strain; wall overrides both
thickness = 1.0_DFP
isPlaneStrain = math%yes
ALLOCATE (obj(2))
CALL SolidMaterialImportFromToml(obj=obj, table=node, materialNames=names, &
                                 tsize=tsize, thickness=thickness, &
                                 isPlaneStrain=isPlaneStrain)
CALL OK(tsize .EQ. 2, "defaults: tsize = 2")
CALL OK(ALL(thickness .EQ. [1.0_DFP, 0.2_DFP]), &
        "defaults: thickness = [1, 0.2]")
CALL OK(ALL(isPlaneStrain .EQV. [math%yes, math%no]), &
        "defaults: isPlaneStrain = [T, F]")
CALL SolidMaterialDeallocate(obj)

! Test 2: other defaults; soil keeps them
thickness = 3.0_DFP
isPlaneStrain = math%no
ALLOCATE (obj(2))
CALL SolidMaterialImportFromToml(obj=obj, table=node, materialNames=names, &
                                 tsize=tsize, thickness=thickness, &
                                 isPlaneStrain=isPlaneStrain)
CALL OK(ALL(thickness .EQ. [3.0_DFP, 0.2_DFP]), &
        "soil keeps the default: thickness = [3, 0.2]")
CALL OK(ALL(isPlaneStrain .EQV. [math%no, math%no]), &
        "soil keeps the default: isPlaneStrain = [F, F]")
CALL SolidMaterialDeallocate(obj)

! Test 3: without the arrays, the import is the same as before
ALLOCATE (obj(2))
CALL SolidMaterialImportFromToml(obj=obj, table=node, materialNames=names, &
                                 tsize=tsize)
CALL OK(tsize .EQ. 2 .AND. ASSOCIATED(obj(2)%ptr), &
        "without the arrays: both materials are read")
CALL SolidMaterialDeallocate(obj)

node => NULL()
DEALLOCATE (table)

! Test 4: the routine that reads the file passes the arrays on
thickness = 1.0_DFP
isPlaneStrain = math%yes
CALL SolidMaterialImportFromToml(obj=obj, tomlName="kernel", &
                                 filename=tomlFileName, tsize=tsize, &
                                 thickness=thickness, &
                                 isPlaneStrain=isPlaneStrain)
CALL OK(tsize .EQ. 2, "from the file: tsize = 2")
CALL OK(ALL(thickness .EQ. [1.0_DFP, 0.2_DFP]) .AND. &
        ALL(isPlaneStrain .EQV. [math%yes, math%no]), &
        "from the file: thickness and isPlaneStrain")
CALL SolidMaterialDeallocate(obj)

END PROGRAM main
