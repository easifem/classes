!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set a vector field to the node coordinates of a mesh
!
! The vector field x (order 1 Lagrange, two space components) lives on
! square_3x2.h5, a square [0, 10] x [0, 10] with six nodes. It is read
! from FieldUtility_test.toml. VectorFieldSetNodeCoord sets the value of
! x at each node of the mesh to the (x, y) coordinates of that node.
! The test compares the value at each local node with the coordinates
! given by the mesh.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldUtility, ONLY: VectorFieldSetNodeCoord
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "FieldUtility_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: x
CLASS(AbstractMesh_), POINTER :: mesh

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="x")
mesh => fedof%GetMeshPointer()

! Test 1: x at each node equals the node coordinates
BLOCK
  REAL(DFP) :: xij(3), val(3)
  INTEGER(I4B) :: ii, tnodes, tsize, vsize
  LOGICAL(LGT) :: isok

  CALL x%Set(VALUE=-1.0_DFP)
  CALL VectorFieldSetNodeCoord(obj=x, mesh=mesh)

  tnodes = mesh%GetTotalNodes()
  isok = .TRUE.
  DO ii = 1, tnodes
    CALL mesh%GetNodeCoord(globalNode=ii, islocal=math%yes, &
                           nodeCoord=xij, tsize=tsize)
    CALL x%Get(VALUE=val, tsize=vsize, globalNode=ii)
    isok = isok .AND. (vsize .EQ. 2)
    isok = isok .AND. ALL(ABS(val(1:2) - xij(1:2)) .LT. tol)
  END DO
  CALL OK(isok, "x(node) = node coordinates")
END BLOCK

! Test 2: the corner (10, 10) is one of the nodes
BLOCK
  REAL(DFP) :: val(3)
  INTEGER(I4B) :: ii, tnodes, vsize
  LOGICAL(LGT) :: found

  tnodes = mesh%GetTotalNodes()
  found = .FALSE.
  DO ii = 1, tnodes
    CALL x%Get(VALUE=val, tsize=vsize, globalNode=ii)
    IF (ALL(ABS(val(1:2) - 10.0_DFP) .LT. tol)) found = .TRUE.
  END DO
  CALL OK(found, "x has the corner (10, 10)")
END BLOCK

NULLIFY (mesh)
CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
