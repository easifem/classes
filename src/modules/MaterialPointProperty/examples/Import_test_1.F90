!> author: Shion Shimizu
! date: 2027-01-02
! summary: Export and IMPORT through a pointer to the parent class
!
! MaterialPointProperty_ is a child of MeshField_. A caller that knows only
! the parent class gets the methods of the child.
!
! - Export writes the records too, and IMPORT keeps the records.
! - The parameters of every element are equal.
! - A plain mesh field can read the group.
! - Other models are one error, in a debug build and in a release build.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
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

CHARACTER(*), PARAMETER :: h5File = "./Import_test_1.h5"
CHARACTER(*), PARAMETER :: group = "/materialPointProperty"
CHARACTER(*), PARAMETER :: tomlFile = "MaterialPointProperty_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField
TYPE(SolidMaterial_), TARGET :: solid1, solid2
TYPE(SolidMaterialPointer_) :: mats(2)
TYPE(MaterialPointProperty_), TARGET :: obj, obj2
CLASS(MeshField_), POINTER :: field
TYPE(MeshField_) :: plain
TYPE(HDF5File_) :: hdf5
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: iel, n1, n2, n3, c1, c2, c3, nerr
REAL(DFP) :: a1(5, 16), a2(5, 16), a3(5, 16)
LOGICAL(LGT) :: isok(2)

CALL Setup()
CALL obj%SetMaterials(materials=mats, medium=1)
CALL obj%EvaluateProps(materials=mats, mesh=mesh, quadField=quadField, &
                       nips=nips)

! Test 1: Export and IMPORT of the child
CALL hdf5%Initiate(filename=h5File, mode="NEW")
CALL hdf5%OPEN()
field => obj
CALL field%Export(hdf5=hdf5, group=group)
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=h5File, mode="READ")
CALL hdf5%OPEN()
CALL obj2%SetMaterials(materials=mats, medium=1)
field => obj2
CALL field%IMPORT(hdf5=hdf5, group=group, mesh=mesh)
CALL OK(field%IsInitiated() .AND. obj2%GetTotalMaterials() .EQ. 2, &
        "the field is read, the records stay")
CALL OK(obj2%IsVarying(1) .AND. .NOT. obj2%IsVarying(2), &
        "the same materials vary")

! Test 2: the values, also in a plain mesh field
CALL plain%IMPORT(hdf5=hdf5, group=group, mesh=mesh)
isok = math%yes
iel_loop: DO iel = 1, SIZE(nips)
  CALL obj%GetElementProps(iel=iel, nips=nips(iel), ans=a1, nrow=n1, &
                           ncol=c1)
  CALL obj2%GetElementProps(iel=iel, nips=nips(iel), ans=a2, nrow=n2, &
                            ncol=c2)
  CALL plain%GetElementValue_(globalElement=iel, islocal=math%yes, &
                              ans=a3, nrow=n3, ncol=c3)
  isok(1) = isok(1) .AND. n1 .EQ. n2 .AND. c1 .EQ. c2 .AND. &
            obj2%GetTotalPoints(iel) .EQ. nips(iel) .AND. &
            ALL(a1(1:n1, 1:c1) .EQ. a2(1:n1, 1:c1))
  isok(2) = isok(2) .AND. n1 .EQ. n3 .AND. c3 .LE. c1 .AND. &
            ALL(a1(1:n1, 1:c3) .EQ. a3(1:n1, 1:c3))
END DO iel_loop
CALL OK(isok(1), "the parameters of every element are equal")
CALL OK(isok(2), "a plain mesh field reads the same blocks")

! Test 3: other models
mats(1)%ptr => solid2
mats(2)%ptr => solid1
CALL obj2%SetMaterials(materials=mats, medium=1)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL field%IMPORT(hdf5=hdf5, group=group, mesh=mesh)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL e%SetStopOnError(math%yes)
CALL OK(nerr .EQ. 1 .AND. .NOT. field%IsInitiated(), &
        "other models: one error, no field")
CALL hdf5%DEALLOCATE()
NULLIFY (field)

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
