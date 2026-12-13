!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Interpolate a vector field into a mesh field
!
! u has order 1 on square_3x2.h5 (two Quadrangle4 elements) and two
! space components. It is set to f(x, y) = (1 + 2x + 3y, 4 - x + y) by
! SetByFunction. GetMeshField interpolates u at the equidistance
! interpolation points of the given order in each element, and inserts
! the vectors in a vector, nodal, space mesh field. The mesh field has
! three rows (spaceCompo is raised to 3), the third row is zero.
!
! The tests check that:
!
! - with order 1, the points are the element nodes, so the values are
!   f at the nodes,
! - with order 2 (9 points), the first four points are the element
!   nodes, and the value at the center (point 9) is the mean of the
!   values at the nodes, since f is linear.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: InterfaceVectorSubroutine
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VectorField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceVectorSubroutine), POINTER :: procptr
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: ipType(3), tElements

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

CALL func%Initiate(NAME="f", returnType=TypeFEVariableOpt%vector, &
                   argType=TypeFEVariableOpt%space, numArgs=4, &
                   numReturns=2)
procptr => linearFunc
CALL func%SetVectorFunctionPointer(func=procptr)

CALL u%Set(VALUE=0.0_DFP)
CALL u%SetByFunction(func=func)

mesh => dom%GetMeshPointer()
tElements = mesh%GetTotalElements()
ipType = TypeInterpolationOpt%equidistance

! Test 1: order 1, the values at the element nodes
BLOCK
  TYPE(MeshField_) :: mf
  LOGICAL(LGT) :: isok(3)

  CALL u%GetMeshField(meshField=mf, order=[1, 1, 1], ipType=ipType)
  CALL OK(mf%IsInitiated(), "order 1: mesh field initiated")

  isok = CheckElements(mf, 4)
  CALL OK(isok(1), "order 1: 3 rows, 4 points, third row zero")
  CALL OK(isok(2), "order 1: value = f at the element nodes")

  CALL mf%DEALLOCATE()
END BLOCK

! Test 2: order 2, nodes and center of each element
BLOCK
  TYPE(MeshField_) :: mf
  LOGICAL(LGT) :: isok(3)

  CALL u%GetMeshField(meshField=mf, order=[2, 2, 2], ipType=ipType)

  isok = CheckElements(mf, 9)
  CALL OK(isok(1), "order 2: 3 rows, 9 points, third row zero")
  CALL OK(isok(2), "order 2: value = f at the element nodes")
  CALL OK(isok(3), "order 2: value at the center")

  CALL mf%DEALLOCATE()
END BLOCK

NULLIFY (mesh)
CALL func%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Checks the values of all elements of mf, which has npts points in
! each element:
! ans(1): 3 rows, npts columns, third row zero
! ans(2): the values at the element nodes are f at the nodes
! ans(3): the value at point 9 (center) is the mean of the node values
FUNCTION CheckElements(mf, npts) RESULT(ans)
  TYPE(MeshField_), INTENT(IN) :: mf
  INTEGER(I4B), INTENT(IN) :: npts
  LOGICAL(LGT) :: ans(3)
  REAL(DFP) :: elemCoord(3, 4), vals(3, 9), mean(2)
  INTEGER(I4B) :: iel, nrow, ncol

  ans = .TRUE.
  vals = 0.0_DFP
  DO iel = 1, tElements
    CALL mesh%GetNodeCoord(nodeCoord=elemCoord, nrow=nrow, ncol=ncol, &
                           globalElement=iel, islocal=math%yes)
    CALL mf%GetSpaceVectorField_(globalElement=iel, ans=vals, nrow=nrow, &
                                 ncol=ncol, islocal=math%yes)
    ans(1) = ans(1) .AND. (nrow .EQ. 3) .AND. (ncol .EQ. npts) .AND. &
             ALL(ABS(vals(3, 1:ncol)) .LT. tol)
    ans(2) = ans(2) .AND. IsFAtNodes(elemCoord, vals)
    mean = SUM(vals(1:2, 1:4), DIM=2) / 4.0_DFP
    ans(3) = ans(3) .AND. ALL(ABS(vals(1:2, 9) - mean) .LT. tol)
  END DO
END FUNCTION CheckElements

! True if the values at the first four points (the element nodes) are
! f at the nodes
FUNCTION IsFAtNodes(xij, val) RESULT(isok)
  REAL(DFP), INTENT(IN) :: xij(:, :)
  REAL(DFP), INTENT(IN) :: val(:, :)
  LOGICAL(LGT) :: isok
  REAL(DFP) :: fx(2)
  INTEGER(I4B) :: ii, nf

  isok = .TRUE.
  DO ii = 1, 4
    CALL linearFunc(xij(:, ii), 3, fx, nf)
    isok = isok .AND. ALL(ABS(val(1:2, ii) - fx) .LT. tol)
  END DO
END FUNCTION IsFAtNodes

SUBROUTINE linearFunc(args, nargs, ans, tsize)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 2
  ans(1) = 1.0_DFP + 2.0_DFP * args(1) + 3.0_DFP * args(2)
  ans(2) = 4.0_DFP - args(1) + args(2)
END SUBROUTINE linearFunc

END PROGRAM main
