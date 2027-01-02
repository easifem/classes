!> author: Shion Shimizu
! date: 2027-01-01
! summary: ImportProps reads back the field that Export wrote
!
! - The parameters and the points of every element are equal.
! - IsInitiated and IsVarying are the ones of the exported object.
! - The group name may end with a slash.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MaterialPointProperty_Class, ONLY: MaterialPointProperty_
USE MeshField_Class, ONLY: InitiateQuadraturePoints
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5File = "./ImportProps_test_1.h5"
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
TYPE(MaterialPointProperty_) :: obj2
INTEGER(I4B) :: iel, n1, n2, nrow, ncol
REAL(DFP) :: a1(5, 16), a2(5, 16)
LOGICAL(LGT) :: isok

CALL Setup()
CALL obj%SetMaterials(materials=mats, medium=1)
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)

CALL hdf5%Initiate(filename=h5File, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/materialPointProperty")
CALL hdf5%DEALLOCATE()

CALL obj2%SetMaterials(materials=mats, medium=1)
CALL hdf5%Initiate(filename=h5File, mode="READ")
CALL hdf5%OPEN()
CALL obj2%ImportProps(materials=mats, hdf5=hdf5, &
                      group="/materialPointProperty/", mesh=mesh, nips=nips)
CALL hdf5%DEALLOCATE()

CALL OK(obj2%IsInitiated(), "the field is read")
CALL OK(obj2%IsVarying(1) .AND. .NOT. obj2%IsVarying(2), &
        "the same materials vary")

isok = math%yes
DO iel = 1, SIZE(nips)
  CALL obj%GetElementProps(iel=iel, nips=nips(iel), ans=a1, nrow=n1, &
                           ncol=ncol)
  CALL obj2%GetElementProps(iel=iel, nips=nips(iel), ans=a2, nrow=nrow, &
                            ncol=n2)
  isok = isok .AND. n1 .EQ. nrow .AND. n2 .EQ. ncol .AND. &
         obj2%GetTotalPoints(iel) .EQ. nips(iel) .AND. &
         ALL(a1(1:n1, 1:n2) .EQ. a2(1:n1, 1:n2))
END DO
CALL OK(isok, "the parameters of every element are equal")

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
