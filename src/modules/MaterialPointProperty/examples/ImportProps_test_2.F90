!> author: Shion Shimizu
! date: 2027-01-01
! summary: ImportProps finds a file that is out of date
!
! Each difference between the file and the input is one error. A debug
! build and a release build both check it.
!
! - The file fits the input: no error.
! - nu of solid 1 changed: its parameters at the first point differ.
! - The materials are in another order: their models differ.
! - Element 1 has another number of points.
! - The group is not in the file.
! - The group has no field, as in an old file of a kernel.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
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

CHARACTER(*), PARAMETER :: h5File = "./ImportProps_test_2.h5"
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
TYPE(SolidMaterial_), TARGET :: solid3
TYPE(SolidMaterialPointer_) :: mats2(2)
TYPE(HDF5File_) :: hdf5
INTEGER(I4B), ALLOCATABLE :: nips2(:)
INTEGER(I4B) :: nerr
LOGICAL(LGT) :: isInit

CALL Setup()
CALL obj%SetMaterials(materials=mats, medium=1)
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)

CALL hdf5%Initiate(filename=h5File, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group=group)
CALL hdf5%WRITE(dsetname="/old/IntR1/nips", vals=nips)
CALL hdf5%DEALLOCATE()
CALL hdf5%Initiate(filename=h5File, mode="READ")
CALL hdf5%OPEN()

! Test 1: the file fits the input
CALL CountErrors(mats, group, nips, nerr, isInit)
CALL OK(nerr .EQ. 0 .AND. isInit, "same input: no error")

! Test 2: a property changed
CALL solid3%ImportFromToml(tomlName="changed", filename=tomlFile)
mats2(1)%ptr => solid3
mats2(2)%ptr => solid2
CALL CountErrors(mats2, group, nips, nerr, isInit)
CALL OK(nerr .EQ. 1, "changed property: one error")

! Test 3: other models
mats2(1)%ptr => solid2
mats2(2)%ptr => solid1
CALL CountErrors(mats2, group, nips, nerr, isInit)
CALL OK(nerr .EQ. 1 .AND. .NOT. isInit, "other models: one error, no field")

! Test 4: another number of points
nips2 = nips
nips2(1) = nips(1) + 1
CALL CountErrors(mats, group, nips2, nerr, isInit)
CALL OK(nerr .EQ. 1 .AND. .NOT. isInit, "other points: one error, no field")

! Test 5: another group
CALL CountErrors(mats, "/other", nips, nerr, isInit)
CALL OK(nerr .EQ. 1 .AND. .NOT. isInit, "no group: one error, no field")

! Test 6: a group without the field
CALL CountErrors(mats, "/old", nips, nerr, isInit)
CALL OK(nerr .EQ. 1 .AND. .NOT. isInit, "old file: one error, no field")
CALL hdf5%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                 CountErrors
!----------------------------------------------------------------------------

!> Number of errors that ImportProps raises for the group with these
! materials and points; isInit tells whether the object has the field after
! it

SUBROUTINE CountErrors(materials, group, points, nerr, isInit)
  TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
  CHARACTER(*), INTENT(IN) :: group
  INTEGER(I4B), INTENT(IN) :: points(:)
  INTEGER(I4B), INTENT(OUT) :: nerr
  LOGICAL(LGT), INTENT(OUT) :: isInit

  TYPE(MaterialPointProperty_) :: obj2

  CALL obj2%SetMaterials(materials=materials, medium=1)
  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj2%ImportProps(materials=materials, hdf5=hdf5, group=group, &
                        mesh=mesh, nips=points)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL e%SetStopOnError(math%yes)
  isInit = obj2%IsInitiated()
  CALL obj2%DEALLOCATE()
END SUBROUTINE CountErrors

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
