!> author: Shion Shimizu
! date: 2026-12-24
! summary: Checks of the keys thickness and isPlaneStrain
!
! With `dom` present, the keys `thickness` and `isPlaneStrain` of a
! solid table are read in a 2D domain. A debug build also checks the
! input. Each case below raises one error and returns, with `tsize` the
! number of materials read before the bad one:
!
! - an array with fewer entries than `materialNames`;
! - a thickness that is not positive;
! - one of the keys in a domain that is not 2D.
!
! A release build does not check the input, so the test runs these
! cases only in a debug build.
!
! The meshes in meshdata are a 2D mesh of triangles and a 3D mesh of one
! hexahedron. The toml file is the one of ImportFromToml_test_6.
PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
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
TYPE(FEDomain_) :: dom2, dom3
REAL(DFP) :: thickness(2)
LOGICAL(LGT) :: isPlaneStrain(2)
INTEGER(I4B) :: tsize, stat, nerr
#ifdef DEBUG_VER
TYPE(String) :: badNames(1)
REAL(DFP) :: shortThickness(1)
#endif

CALL e%SetQuietMode(math%yes)
CALL ImportDomain("./meshdata/small_tri3_mesh.h5", dom2)
CALL ImportDomain("./meshdata/small_hexa8_mesh.h5", dom3)
CALL OK(dom2%GetNSD() .EQ. 2 .AND. dom3%GetNSD() .EQ. 3, &
        "setup: a 2D and a 3D domain")

CALL GetValue(table=table, filename=tomlFileName)
node => NULL()
CALL toml_get(table, "kernel", node, requested=.FALSE., stat=stat)
names(1) = "soil"
names(2) = "wall"

! Test 1: a 2D domain, no error
nerr = e%GetCounter(EXCEPTION_ERROR)
thickness = 1.0_DFP
isPlaneStrain = math%yes
ALLOCATE (obj(2))
CALL SolidMaterialImportFromToml(obj=obj, table=node, materialNames=names, &
                                 tsize=tsize, dom=dom2, &
                                 thickness=thickness, &
                                 isPlaneStrain=isPlaneStrain)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr .AND. tsize .EQ. 2, &
        "2D domain: no error, tsize = 2")
CALL OK(ALL(thickness .EQ. [1.0_DFP, 0.2_DFP]) .AND. &
        ALL(isPlaneStrain .EQV. [math%yes, math%no]), &
        "2D domain: thickness and isPlaneStrain")
CALL SolidMaterialDeallocate(obj)

#ifdef DEBUG_VER
CALL e%SetStopOnError(math%no)

! Test 2: an array shorter than materialNames
nerr = e%GetCounter(EXCEPTION_ERROR)
ALLOCATE (obj(2))
CALL SolidMaterialImportFromToml(obj=obj, table=node, materialNames=names, &
                                 tsize=tsize, thickness=shortThickness)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "short array: one error")
CALL OK(tsize .EQ. 0, "short array: tsize = 0")
CALL SolidMaterialDeallocate(obj)

! Test 3: a 3D domain and a table without the keys: no error
nerr = e%GetCounter(EXCEPTION_ERROR)
ALLOCATE (obj(2))
CALL SolidMaterialImportFromToml(obj=obj, table=node, &
                                 materialNames=names(1:1), tsize=tsize, &
                                 dom=dom3, thickness=thickness, &
                                 isPlaneStrain=isPlaneStrain)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr .AND. tsize .EQ. 1, &
        "3D domain, soil without the keys: no error")
CALL SolidMaterialDeallocate(obj)

! Test 4: a 3D domain and a table with the keys
nerr = e%GetCounter(EXCEPTION_ERROR)
ALLOCATE (obj(2))
CALL SolidMaterialImportFromToml(obj=obj, table=node, materialNames=names, &
                                 tsize=tsize, dom=dom3, &
                                 thickness=thickness, &
                                 isPlaneStrain=isPlaneStrain)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "3D domain, wall with the keys: one error")
CALL OK(tsize .EQ. 1, "3D domain, wall with the keys: tsize = 1")
CALL SolidMaterialDeallocate(obj)

node => NULL()
CALL toml_get(table, "kernelBad", node, requested=.FALSE., stat=stat)

! Test 5: a thickness that is not positive
nerr = e%GetCounter(EXCEPTION_ERROR)
badNames(1) = "plate"
ALLOCATE (obj(1))
CALL SolidMaterialImportFromToml(obj=obj, table=node, &
                                 materialNames=badNames, tsize=tsize, &
                                 thickness=thickness)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "thickness = 0: one error")
CALL OK(tsize .EQ. 0, "thickness = 0: tsize = 0")
CALL SolidMaterialDeallocate(obj)

CALL e%SetStopOnError(math%yes)
#endif

node => NULL()
DEALLOCATE (table)
CALL dom2%DEALLOCATE()
CALL dom3%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                               ImportDomain
!----------------------------------------------------------------------------

!> Read the domain `dom` from the mesh file `filename`

SUBROUTINE ImportDomain(filename, dom)
  CHARACTER(*), INTENT(IN) :: filename
  TYPE(FEDomain_), INTENT(INOUT) :: dom
  TYPE(HDF5File_) :: hdf5

  CALL hdf5%Initiate(filename=filename, mode="READ")
  CALL hdf5%OPEN()
  CALL dom%IMPORT(hdf5=hdf5, group="")
  CALL hdf5%DEALLOCATE()
END SUBROUTINE ImportDomain

END PROGRAM main
