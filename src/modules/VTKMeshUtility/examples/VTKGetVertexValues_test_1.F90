!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Values of nodal fields at the points of the linear grid
!
! The fields of VTKMeshUtility_test.toml live on the unit square with
! nine nodes. They are set by f(x, y) = 1 + 2 x + 3 y + x y and
! g(x, y) = [f(x, y), 4 - x + y]. The vertex values returned by
! VTKGetVertexValues must equal the functions at the points of
! VTKGetLinearGrid.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: InterfaceVectorSubroutine
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE VectorField_Class, ONLY: VectorField_
USE VTKMeshUtility, ONLY: VTKGetLinearGrid
USE VTKMeshUtility, ONLY: VTKGetVertexValues
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VTKMeshUtility_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: ufedof, ugeofedof, vfedof, vgeofedof, wfedof, &
                        wgeofedof
TYPE(ScalarField_) :: u, w
TYPE(VectorField_) :: v
TYPE(UserFunction_) :: sfunc, vfunc
PROCEDURE(InterfaceScalarSubroutine), POINTER :: sptr
PROCEDURE(InterfaceVectorSubroutine), POINTER :: vptr
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP), ALLOCATABLE :: points(:, :), values(:, :)
INTEGER(I4B), ALLOCATABLE :: connectivity(:), offsets(:)
INTEGER(INT8), ALLOCATABLE :: types(:)
INTEGER(I4B) :: nPoints

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL sfunc%Initiate(NAME="f", returnType=TypeFEVariableOpt%scalar, &
                    argType=TypeFEVariableOpt%space, numArgs=4, &
                    numReturns=1)
sptr => scalarFunc
CALL sfunc%SetScalarFunctionPointer(func=sptr)

CALL vfunc%Initiate(NAME="g", returnType=TypeFEVariableOpt%vector, &
                    argType=TypeFEVariableOpt%space, numArgs=4, &
                    numReturns=2)
vptr => vectorFunc
CALL vfunc%SetVectorFunctionPointer(func=vptr)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=ufedof, geofedof=ugeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL v%ImportFromToml(fedof=vfedof, geofedof=vgeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="v")
CALL w%ImportFromToml(fedof=wfedof, geofedof=wgeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="w")

CALL u%Set(VALUE=0.0_DFP)
CALL u%SetByFunction(func=sfunc)
CALL v%Set(VALUE=0.0_DFP)
CALL v%SetByFunction(func=vfunc)
CALL w%Set(VALUE=0.0_DFP)
CALL w%SetByFunction(func=sfunc)

mesh => dom%GetMeshPointer()
CALL VTKGetLinearGrid(mesh=mesh, points=points, &
                      connectivity=connectivity, offsets=offsets, &
                      types=types)
nPoints = SIZE(points, 2)

! Test 1: scalar field of order 1, one value per point
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: want
  LOGICAL :: isok
  CALL VTKGetVertexValues(field=u, nPoints=nPoints, values=values)
  CALL OK(ALL(SHAPE(values) .EQ. [1, nPoints]), &
          "scalar: values has shape (1, nPoints)")
  isok = .TRUE.
  DO ii = 1, nPoints
    CALL scalarFunc(points(:, ii), 3, want)
    isok = isok .AND. ABS(values(1, ii) - want) .LT. tol
  END DO
  CALL OK(isok, "scalar: values equal f at the points")
END BLOCK

! Test 2: vector field with two components, padded to three
BLOCK
  INTEGER(I4B) :: ii, tsize
  REAL(DFP) :: want(2)
  LOGICAL :: isok
  CALL VTKGetVertexValues(field=v, nPoints=nPoints, values=values)
  CALL OK(ALL(SHAPE(values) .EQ. [3, nPoints]), &
          "vector: values has shape (3, nPoints)")
  isok = .TRUE.
  DO ii = 1, nPoints
    CALL vectorFunc(points(:, ii), 3, want, tsize)
    isok = isok .AND. ALL(ABS(values(1:2, ii) - want) .LT. tol)
  END DO
  CALL OK(isok, "vector: components 1, 2 equal g at the points")
  CALL OK(ALL(values(3, :) .EQ. 0.0_DFP), "vector: component 3 is zero")
END BLOCK

! Test 3: scalar field of order 2, the vertex DOFs come first
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: want
  LOGICAL :: isok
  CALL VTKGetVertexValues(field=w, nPoints=nPoints, values=values)
  CALL OK(ALL(SHAPE(values) .EQ. [1, nPoints]), &
          "order 2: values has shape (1, nPoints)")
  isok = .TRUE.
  DO ii = 1, nPoints
    CALL scalarFunc(points(:, ii), 3, want)
    isok = isok .AND. ABS(values(1, ii) - want) .LT. tol
  END DO
  CALL OK(isok, "order 2: values equal f at the points")
END BLOCK

NULLIFY (mesh)
CALL u%DEALLOCATE()
CALL v%DEALLOCATE()
CALL w%DEALLOCATE()
CALL ufedof%DEALLOCATE()
CALL ugeofedof%DEALLOCATE()
CALL vfedof%DEALLOCATE()
CALL vgeofedof%DEALLOCATE()
CALL wfedof%DEALLOCATE()
CALL wgeofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
IF (ALLOCATED(points)) DEALLOCATE (points)
IF (ALLOCATED(values)) DEALLOCATE (values)
IF (ALLOCATED(connectivity)) DEALLOCATE (connectivity)
IF (ALLOCATED(offsets)) DEALLOCATE (offsets)
IF (ALLOCATED(types)) DEALLOCATE (types)

CONTAINS

SUBROUTINE scalarFunc(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = 1.0_DFP + 2.0_DFP * args(1) + 3.0_DFP * args(2) &
        + args(1) * args(2)
END SUBROUTINE scalarFunc

SUBROUTINE vectorFunc(args, nargs, ans, tsize)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 2
  CALL scalarFunc(args, nargs, ans(1))
  ans(2) = 4.0_DFP - args(1) + args(2)
END SUBROUTINE vectorFunc

END PROGRAM main
