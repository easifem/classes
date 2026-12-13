!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Write a vector and a scalar mesh field to VTK files
!
! WriteData writes the mesh field to a VTK PolyData (.vtp) file.
! nodeCoordField is a vector mesh field with 3 components which
! contains the coordinates of the points where the data is defined.
!
! - The interpolation points field is a vector field, so it is its own
!   nodeCoordField.
! - A scalar field f = x + y at the quadrature points uses the
!   quadrature points field as nodeCoordField.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MeshField_Class, ONLY: InitiateInterpolationPoints
USE MeshField_Class, ONLY: InitiateQuadraturePoints
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractMeshField_test.toml"
INTEGER(I4B), PARAMETER :: nsd = 2
INTEGER(I4B), PARAMETER :: order(3) = 2, &
                           ipType(3) = TypeInterpolationOpt%Equidistance

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
CLASS(AbstractMesh_), POINTER :: mesh

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      fileName=tomlFileName, tomlName="u")
mesh => dom%GetMeshPointer()

! Test 1: write a vector field, the interpolation points
BLOCK
  CHARACTER(*), PARAMETER :: vtkFileName = "WriteData_test_1_vec.vtp"
  TYPE(MeshField_) :: obj
  LOGICAL(LGT) :: isok

  CALL InitiateInterpolationPoints( &
    obj=obj, order=order, ipType=ipType, fedof=fedof, mesh=mesh, &
    engine=engineopt%native_serial)

  CALL obj%WriteData(filename=vtkFileName, nodeCoordField=obj)

  INQUIRE (FILE=vtkFileName, EXIST=isok)
  CALL OK(isok, "WriteData (vector)")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: write a scalar field at the quadrature points
BLOCK
  CHARACTER(*), PARAMETER :: vtkFileName = "WriteData_test_1_sca.vtp"
  TYPE(MeshField_) :: quadField, obj
  TYPE(UserFunction_) :: func
  PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr
  INTEGER(I4B) :: iel
  LOGICAL(LGT) :: isok

  CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                                geofedof=geofedof, &
                                engine=engineopt%native_serial)

  CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                     argType=fevaropt%space, numArgs=nsd)
  fptr => SumXY
  CALL func%SetScalarFunctionPointer(func=fptr)

  CALL obj%Initiate(quadField=quadField, func=func, name="f", &
                    engine=engineopt%native_serial)
  DO iel = 1, mesh%GetTotalElements()
    CALL obj%Insert(quadField=quadField, func=func, globalElement=iel, &
                    islocal=math%yes)
  END DO

  CALL obj%WriteData(filename=vtkFileName, nodeCoordField=quadField)

  INQUIRE (FILE=vtkFileName, EXIST=isok)
  CALL OK(isok, "WriteData (scalar)")

  CALL obj%DEALLOCATE()
  CALL quadField%DEALLOCATE()
  CALL func%DEALLOCATE()
END BLOCK

NULLIFY (mesh)
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE SumXY(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1) + args(2)
END SUBROUTINE SumXY

END PROGRAM main
