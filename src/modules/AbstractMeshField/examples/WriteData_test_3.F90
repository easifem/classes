!> author: Shion Shimizu
! date: 2026-12-18
! summary: WriteData of a matrix field
!
! WriteData of a matrix field of shape [dim1, dim2, n] writes the points
! of nodeCoordField and dim1 * dim2 components per point. The test
! writes a 2 x 2 matrix field at the interpolation points. It also
! writes a vector field with the same name, 4 components and the same
! values in the same order. The two files must be the same. Before the
! fix, WriteData of a matrix field wrote its values as the points.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableMatrix
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableVector
USE BaseType, ONLY: TypeInterpolationOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FEVariable_Method, ONLY: NodalVariable
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MeshField_Class, ONLY: InitiateInterpolationPoints
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractMeshField_test.toml"
CHARACTER(*), PARAMETER :: file1 = "WriteData_test_3_mat.vtp", &
                           file2 = "WriteData_test_3_vec.vtp"
INTEGER(I4B), PARAMETER :: order(3) = 2, &
                           ipType(3) = TypeInterpolationOpt%Equidistance

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: xijField, mat, vec
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: telements, nip, iel, nrow, ncol, ip
REAL(DFP), ALLOCATABLE :: xij(:, :), mval(:, :, :)
TYPE(FEVariable_) :: fevar

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      fileName=tomlFileName, tomlName="u")
mesh => dom%GetMeshPointer()
telements = mesh%GetTotalElements()

CALL InitiateInterpolationPoints( &
  obj=xijField, order=order, ipType=ipType, fedof=fedof, mesh=mesh, &
  engine=engineopt%native_serial)
nip = xijField%GetMaxNNE()

CALL mat%Initiate( &
  name="m", fieldType=fieldopt%normal, engine=engineopt%native_serial, &
  defineOn=fevaropt%nodal, varType=fevaropt%space, &
  rank=fevaropt%matrix, s=[2, 2, nip], mesh=mesh)
CALL vec%Initiate( &
  name="m", fieldType=fieldopt%normal, engine=engineopt%native_serial, &
  defineOn=fevaropt%nodal, varType=fevaropt%space, &
  rank=fevaropt%vector, s=[4, nip], mesh=mesh)

! m(i, j) at point p is x_p + 10 i + 100 j
ALLOCATE (xij(3, nip), mval(2, 2, nip))
DO iel = 1, telements
  CALL xijField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                     nrow=nrow, ncol=ncol, &
                                     islocal=math%yes)
  DO ip = 1, ncol
    mval(:, 1, ip) = xij(1, ip) + [110.0_DFP, 120.0_DFP]
    mval(:, 2, ip) = xij(1, ip) + [210.0_DFP, 220.0_DFP]
  END DO
  fevar = NodalVariable(mval(:, :, 1:ncol), TypeFEVariableMatrix, &
                        TypeFEVariableSpace)
  CALL mat%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
  fevar = NodalVariable(RESHAPE(mval(:, :, 1:ncol), [4, ncol]), &
                        TypeFEVariableVector, TypeFEVariableSpace)
  CALL vec%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
END DO

CALL mat%WriteData(filename=file1, nodeCoordField=xijField)
CALL vec%WriteData(filename=file2, nodeCoordField=xijField)

CALL OK(SameFile(file1, file2), &
        "WriteData of a matrix field: points of nodeCoordField, 4 components")

NULLIFY (mesh)
CALL mat%DEALLOCATE()
CALL vec%DEALLOCATE()
CALL xijField%DEALLOCATE()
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
