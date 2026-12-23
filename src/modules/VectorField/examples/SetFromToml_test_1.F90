!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set the values of a vector field from a toml table
!
! SetFromToml(table) reads the keys isUserFunction, nodalValueType and
! value of the table. With nodalValueType = "Constant" it sets all
! components of all nodes to the one value; the default of value is 0.
! With isUserFunction = true it reads the [function] table and calls
! SetByFunction.
!
! The input is SetFromToml_test_1.toml: order 1 Lagrange on
! square_3x2.h5 (six nodes, two space components) and three tables.
!
! The tests check that:
!
! - [constValue] sets all 12 values to 3.5,
! - [vectorValue] sets the vector of each node to (1, -2),
! - [defaultValue] has no value key, so all values become 0,
! - [userFunc] (lua function, f = (x + 2y, 3 - x)) sets the vector of
!   each node to f at the node.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "SetFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
REAL(DFP) :: raw(12)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: constant value for all components
BLOCK
  CALL u%Set(VALUE=1.0_DFP)
  node => NULL()
  CALL toml_get(table, "constValue", node)
  CALL u%SetFromToml(table=node)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=raw, &
                     tsize=tsize)
  CALL OK(tsize .EQ. 12, "tsize")
  CALL OK(ALL(ABS(raw - 3.5_DFP) .LT. tol), "constant value")
END BLOCK

! Test 2: no value key, the default is 0
BLOCK
  CALL u%Set(VALUE=1.0_DFP)
  node => NULL()
  CALL toml_get(table, "defaultValue", node)
  CALL u%SetFromToml(table=node)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=raw, &
                     tsize=tsize)
  CALL OK(ALL(ABS(raw) .LT. tol), "default value 0")
END BLOCK

! Test 3: user function (lua)
BLOCK
  CLASS(AbstractMesh_), POINTER :: mesh
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: vec(2)
  INTEGER(I4B) :: ii, nrow, ncol
  LOGICAL(LGT) :: isok

  CALL u%Set(VALUE=0.0_DFP)
  node => NULL()
  CALL toml_get(table, "userFunc", node)
  CALL u%SetFromToml(table=node)

  mesh => dom%GetMeshPointer()
  ALLOCATE (xij(3, mesh%GetTotalNodes()))
  CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol)

  isok = .TRUE.
  DO ii = 1, ncol
    CALL u%Get(VALUE=vec, tsize=tsize, globalNode=ii)
    isok = isok .AND. ALL(ABS(vec - velocity(xij(:, ii))) .LT. tol)
  END DO
  CALL OK(isok, "user function: u = f at the nodes")
  NULLIFY (mesh)
END BLOCK

! Test 4: constant vector, one number for each component
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: vec(2)

  CALL u%Set(VALUE=0.0_DFP)
  node => NULL()
  CALL toml_get(table, "vectorValue", node)
  CALL u%SetFromToml(table=node)
  DO ii = 1, 6
    CALL u%Get(VALUE=vec, tsize=tsize, globalNode=ii)
    raw(2 * ii - 1:2 * ii) = vec - [1.0_DFP, -2.0_DFP]
  END DO
  CALL OK(ALL(ABS(raw) .LT. tol), "constant vector")
END BLOCK

node => NULL()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
node => NULL()
DEALLOCATE (table)

CONTAINS

! The same function as Velocity in SetFromToml_test_1.lua
FUNCTION velocity(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  REAL(DFP) :: ans(2)
  ans(1) = x(1) + 2.0_DFP * x(2)
  ans(2) = 3.0_DFP - x(1)
END FUNCTION velocity

END PROGRAM main
