!> author: Shion Shimizu
! date: 2026-12-18
! summary: WriteData of a vector field without a mesh
!
! WriteData of a vector field takes the number of elements from the
! field (tSize), not from its mesh. The test writes the interpolation
! points field, a vector field with 3 components, to a VTK file. It
! then exports the field to HDF5 and imports it without a mesh, so the
! new field has no mesh pointer. Its VTK file must be the same as the
! file of the original field. Before the fix, WriteData read the number
! of cells from the missing mesh.
!
! A constant field stores one element only, so it does not match the
! points field. In a debug build WriteData raises an error for it. A
! release build has no check, so the test writes it only in a debug
! build.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableVector
USE BaseType, ONLY: TypeInterpolationOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEVariable_Method, ONLY: NodalVariable
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: InitiateInterpolationPoints
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractMeshField_test.toml"
CHARACTER(*), PARAMETER :: h5FileName = "WriteData_test_2.h5"
CHARACTER(*), PARAMETER :: file1 = "WriteData_test_2_a.vtp", &
                           file2 = "WriteData_test_2_b.vtp"
INTEGER(I4B), PARAMETER :: order(3) = 2, &
                           ipType(3) = TypeInterpolationOpt%Equidistance

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: obj, obj2
TYPE(HDF5File_) :: h5
CLASS(AbstractMesh_), POINTER :: mesh, meshptr

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      fileName=tomlFileName, tomlName="u")
mesh => dom%GetMeshPointer()

CALL InitiateInterpolationPoints( &
  obj=obj, order=order, ipType=ipType, fedof=fedof, mesh=mesh, &
  engine=engineopt%native_serial)
CALL obj%WriteData(filename=file1, nodeCoordField=obj)

CALL h5%Initiate(filename=h5FileName, mode="NEW")
CALL h5%OPEN()
CALL obj%Export(hdf5=h5, group="/field")
CALL h5%DEALLOCATE()

CALL h5%Initiate(filename=h5FileName, mode="READ")
CALL h5%OPEN()
CALL obj2%IMPORT(hdf5=h5, group="/field")
CALL h5%DEALLOCATE()

! Test 1: the imported field has no mesh
meshptr => obj2%GetMeshPointer()
CALL OK(.NOT. ASSOCIATED(meshptr), "imported field has no mesh")

! Test 2: WriteData without a mesh gives the same file
CALL obj2%WriteData(filename=file2, nodeCoordField=obj2)
CALL OK(SameFile(file1, file2), "WriteData without a mesh")

! Test 3: a constant vector field is a debug error
#ifdef DEBUG_VER
BLOCK
  CHARACTER(*), PARAMETER :: file3 = "WriteData_test_2_c.vtp"
  TYPE(MeshField_) :: cfield
  TYPE(FEVariable_) :: fevar
  INTEGER(I4B) :: nerr

  CALL cfield%Initiate( &
    name="constVec", fieldType=fieldopt%constant, &
    engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
    varType=fevaropt%constant, rank=fevaropt%vector, s=[3], mesh=mesh)
  fevar = NodalVariable([1.0_DFP, 2.0_DFP, 3.0_DFP], &
                        TypeFEVariableVector, TypeFEVariableConstant)
  CALL cfield%Insert(globalElement=1, islocal=math%yes, fevar=fevar)

  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL cfield%WriteData(filename=file3, nodeCoordField=obj)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL e%SetStopOnError(math%yes)
  CALL OK(nerr .GE. 1, "WriteData of a constant field: debug error")
  CALL cfield%DEALLOCATE()
END BLOCK
#else
CALL OK(.TRUE., "release build: no check, constant field not written")
#endif

NULLIFY (mesh, meshptr)
CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

FUNCTION SameFile(a, b) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: a, b
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: ua, ub, na, nb
  CHARACTER(:), ALLOCATABLE :: ca, cb

  ans = .FALSE.
  INQUIRE (FILE=a, SIZE=na)
  INQUIRE (FILE=b, SIZE=nb)
  IF (na .LE. 0 .OR. na .NE. nb) RETURN
  ALLOCATE (CHARACTER(na) :: ca, cb)
  OPEN (newunit=ua, file=a, access="stream", form="unformatted", &
        status="old", action="read")
  OPEN (newunit=ub, file=b, access="stream", form="unformatted", &
        status="old", action="read")
  READ (ua) ca
  READ (ub) cb
  CLOSE (ua)
  CLOSE (ub)
  ans = ca .EQ. cb
END FUNCTION SameFile

END PROGRAM main
