!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set a vector field to the coordinates of its DOFs
!
! SetHigherOrderNodeCoord sets the value of each DOF of a Lagrange
! field to the coordinates of the DOF. u has order 2 on square_3x2.h5
! (two Quadrangle4 elements, 15 DOFs) and two space components.
!
! The tests check that:
!
! - the vertex DOFs (1 to 6) get the coordinates of the mesh nodes,
! - all DOFs get the same values as SetByFunction with f(x, y) = (x, y),
!   since Lagrange interpolation of f gives f at the DOF points.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: InterfaceVectorSubroutine
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "SetHigherOrderNodeCoord_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u, v
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceVectorSubroutine), POINTER :: procptr
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP), ALLOCATABLE :: xij(:, :)
REAL(DFP) :: found(2, 15), want(2, 15)
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL v%Initiate(name="v", engine="NATIVE_SERIAL", spaceCompo=2, &
                fedof=fedof, geofedof=geofedof)

CALL u%Set(VALUE=-1.0_DFP)
CALL u%SetHigherOrderNodeCoord()

! Test 1: the vertex DOFs are the mesh nodes
BLOCK
  LOGICAL(LGT) :: isok
  REAL(DFP) :: vec(2)
  INTEGER(I4B) :: ii, tsize

  mesh => dom%GetMeshPointer()
  ALLOCATE (xij(3, mesh%GetTotalNodes()))
  CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol)

  CALL OK(fedof%GetTotalDOF() .EQ. 15, "15 DOFs")

  isok = .TRUE.
  DO ii = 1, ncol
    CALL u%Get(VALUE=vec, tsize=tsize, globalNode=ii)
    isok = isok .AND. ALL(ABS(vec - xij(1:2, ii)) .LT. tol)
  END DO
  CALL OK(isok, "vertex DOFs = node coordinates")
END BLOCK

! Test 2: same values as SetByFunction with f(x, y) = (x, y)
BLOCK
  CALL func%Initiate(NAME="f", returnType=TypeFEVariableOpt%vector, &
                     argType=TypeFEVariableOpt%space, numArgs=4, &
                     numReturns=2)
  procptr => coordFunc
  CALL func%SetVectorFunctionPointer(func=procptr)

  CALL v%Set(VALUE=0.0_DFP)
  CALL v%SetByFunction(func=func)

  CALL u%Get(VALUE=found, nrow=nrow, ncol=ncol, &
             storageFMT=TypeFieldOpt%storageFormatNodes)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 15, "nrow, ncol")
  CALL v%Get(VALUE=want, nrow=nrow, ncol=ncol, &
             storageFMT=TypeFieldOpt%storageFormatNodes)
  CALL OK(MAXVAL(ABS(found - want)) .LT. tol, &
          "all DOFs = SetByFunction(x, y)")
  CALL OK(MINVAL(found) .GE. -tol .AND. &
          MAXVAL(found) .LE. 10.0_DFP + tol, "all DOFs inside the square")
END BLOCK

NULLIFY (mesh)
CALL func%DEALLOCATE()
CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
IF (ALLOCATED(xij)) DEALLOCATE (xij)

CONTAINS

SUBROUTINE coordFunc(args, nargs, ans, tsize)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 2
  ans(1) = args(1)
  ans(2) = args(2)
END SUBROUTINE coordFunc

END PROGRAM main
