!> author: Shion Shimizu
! date: 2027-01-01
! summary: Export writes the field and the records of the materials
!
! - The group has the number of materials, the points of every element and
!   the record of each material.
! - The field is in the group itself, as for a mesh field.
! - The field stores 2 parameters at each point for solid 1. It stores 5
!   parameters once for solid 2, because they are constants.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MaterialPointProperty_Class, ONLY: MaterialPointProperty_
USE MeshField_Class, ONLY: InitiateQuadraturePoints
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5File = "./Export_test_1.h5"
CHARACTER(*), PARAMETER :: group = "/materialPointProperty"
CHARACTER(*), PARAMETER :: tomlFile = "MaterialPointProperty_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField
TYPE(SolidMaterial_), TARGET :: solid1, solid2
TYPE(SolidMaterialPointer_) :: mats(2)
TYPE(MaterialPointProperty_) :: obj
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B), ALLOCATABLE :: nips(:)
TYPE(HDF5File_) :: hdf5
INTEGER(I4B) :: tMaterials, want, iel
INTEGER(I4B), ALLOCATABLE :: fileNips(:)
REAL(DFP), ALLOCATABLE :: val(:)

CALL Setup()
CALL obj%SetMaterials(materials=mats, medium=1)
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)

CALL hdf5%Initiate(filename=h5File, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group=group)
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=h5File, mode="READ")
CALL hdf5%OPEN()

! Test 1: the materials and the points
CALL hdf5%READ(dsetname=group//"/IntR0/tMaterials", vals=tMaterials)
CALL OK(tMaterials .EQ. 2, "number of materials")
CALL OK(hdf5%PathExists(group//"/material1/StringR0/modelName") .AND. &
        hdf5%PathExists(group//"/material2/StringR0/modelName"), &
        "one record per material")
CALL hdf5%READ(dsetname=group//"/IntR1/nips", vals=fileNips)
CALL OK(ALL(fileNips .EQ. nips), "points of every element")

! Test 2: the size of the field
want = 0
DO iel = 1, SIZE(nips)
  want = want + MERGE(2 * nips(iel), 5, MOD(iel, 2) .EQ. 1)
END DO
CALL hdf5%READ(dsetname=group//"/RealR1/val", vals=val)
CALL OK(SIZE(val) .EQ. want, "one column per element for the constants")
CALL hdf5%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                       Setup
!----------------------------------------------------------------------------

!> Mesh, quadrature points and their number per element; "varying" in the
! odd elements, "plastic" in the even elements (medium 1)

SUBROUTINE Setup()
  INTEGER(I4B) :: iel, tsize

  CALL e%SetQuietMode(math%yes)
  CALL dom%ImportFromToml(fileName=tomlFile, tomlName="domain")
  CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        fileName=tomlFile, tomlName="u")
  mesh => dom%GetMeshPointer()
  CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                                geofedof=geofedof, &
                                engine=engineopt%native_serial)

  ALLOCATE (nips(mesh%GetTotalElements()))
  CALL fedof%GetTotalQuadraturePoints_(ans=nips, tsize=tsize)
  CALL OK(tsize .GT. 3 .AND. MINVAL(nips) .GT. 1, &
          "setup: the mesh has elements with several points")
  DO iel = 1, tsize
    CALL mesh%SetMaterial(medium=1, &
                          material=MERGE(1, 2, MOD(iel, 2) .EQ. 1), &
                          globalElement=iel, islocal=math%yes)
  END DO

  CALL solid1%ImportFromToml(tomlName="varying", filename=tomlFile)
  CALL solid2%ImportFromToml(tomlName="plastic", filename=tomlFile)
  mats(1)%ptr => solid1
  mats(2)%ptr => solid2
END SUBROUTINE Setup

END PROGRAM main
