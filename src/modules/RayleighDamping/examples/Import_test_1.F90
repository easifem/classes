! Import_test_1: IMPORT reads back the field that Export wrote
! - space: the values of every element are equal after the round trip
! - IMPORT keeps the input of ImportFromToml: IsActive, IsVarying and
!   IsMassProportional are the ones of the exported object

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: InitiateQuadraturePoints
USE MeshField_Class, ONLY: MeshField_
USE RayleighDamping_Class, ONLY: RayleighDamping_
USE ScalarField_Class, ONLY: ScalarField_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "RayleighDamping_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField
TYPE(RayleighDamping_) :: obj
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B), ALLOCATABLE :: nips(:)
TYPE(HDF5File_) :: hdf5
TYPE(RayleighDamping_) :: obj2
INTEGER(I4B) :: iel, nr, n1, n2
REAL(DFP) :: a1(2, 16), a2(2, 16)
LOGICAL(LGT) :: isok

CALL Setup()
CALL ReadTable("space", obj)
CALL obj%EvaluateCoeff(mesh=mesh, medium=1, quadField=quadField)

CALL hdf5%Initiate(filename="./Import_test_1.h5", mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/rayleighDamping/")
CALL hdf5%DEALLOCATE()

! obj2 reads the same table, then the field from the file
CALL ReadTable("space", obj2)
CALL hdf5%Initiate(filename="./Import_test_1.h5", mode="READ")
CALL hdf5%OPEN()
CALL obj2%IMPORT(hdf5=hdf5, group="/rayleighDamping/", mesh=mesh)
CALL hdf5%DEALLOCATE()

isok = .TRUE.
DO iel = 1, SIZE(nips)
  CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                            ans=a1, nrow=nr, ncol=n1)
  CALL obj2%GetElementValue_(globalElement=iel, islocal=math%yes, &
                             ans=a2, nrow=nr, ncol=n2)
  isok = isok .AND. n1 .EQ. n2
  IF (n1 .GT. 0) isok = isok .AND. ALL(a1(:, 1:n1) .EQ. a2(:, 1:n1))
END DO
CALL OK(isok, "the values of every element are equal")
CALL OK(obj%IsActive() .AND. obj2%IsActive(), &
        "IMPORT keeps the input: IsActive is true")
CALL OK(obj2%IsVarying() .EQV. obj%IsVarying(), &
        "IMPORT keeps the input: IsVarying")
CALL OK(obj2%IsMassProportional() .EQV. obj%IsMassProportional(), &
        "IMPORT keeps the input: IsMassProportional")

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Setup
!----------------------------------------------------------------------------

!> Mesh, quadrature points and their number per element; solid1 in the
! odd elements, solid2 in the even elements (medium 1)

SUBROUTINE Setup()
  INTEGER(I4B) :: iel, nrow
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)
  CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
  CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        fileName=tomlFileName, tomlName="u")
  mesh => dom%GetMeshPointer()
  CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                                geofedof=geofedof, &
                                engine=engineopt%native_serial)

  ALLOCATE (nips(mesh%GetTotalElements()), xij(3, quadField%GetMaxNNE()))
  CALL OK(SIZE(nips) .GT. 1, "setup: the mesh has elements")
  DO iel = 1, SIZE(nips)
    CALL mesh%SetMaterial(medium=1, &
                          material=MERGE(1, 2, MOD(iel, 2) .EQ. 1), &
                          globalElement=iel, islocal=math%yes)
    CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                        nrow=nrow, ncol=nips(iel), &
                                        islocal=math%yes)
  END DO
END SUBROUTINE Setup

!----------------------------------------------------------------------------
!                                                                  ReadTable
!----------------------------------------------------------------------------

!> `rd%ImportFromToml` with the table `name` of the toml file

SUBROUTINE ReadTable(name, rd)
  CHARACTER(*), INTENT(IN) :: name
  TYPE(RayleighDamping_), INTENT(INOUT) :: rd
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat

  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, name, node, origin=origin, stat=stat)
  CALL rd%ImportFromToml(table=node, &
                         materialNames=[String("solid1"), String("solid2")])
  NULLIFY (node)
END SUBROUTINE ReadTable

END PROGRAM main
