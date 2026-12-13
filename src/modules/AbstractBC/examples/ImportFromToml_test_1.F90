!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a boundary condition from a toml file or a toml table
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The input is ImportFromToml_test_1.toml. The domain is square_3x2.h5.
!
! - [bc] is a constant condition: value 20, idof 2, bottom edge.
! - [spaceBC] is a space condition with the values 1, 2, 3 on the three
!   DOFs of the bottom edge (H1 Lagrange of order 1).
!
! The tests check that:
!
! - the file version (tomlName and filename) gives an initiated object
!   with the idof, nodal value type, value and boundary mesh ids of [bc],
! - the table version reads the same data from the table [bc],
! - a space condition reads a vector value; Get returns it.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE DirichletBC_Class, ONLY: DirichletBC_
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
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(DirichletBC_) :: obj

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

! Test 1: import [bc] from the file
BLOCK
  CALL obj%ImportFromToml(dom=dom, tomlName="bc", filename=tomlFileName)
  CALL OK(IsBottomConstant(), "file: [bc] imported")
END BLOCK

! Test 2: import [bc] from a toml table
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node

  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, "bc", node)

  CALL obj%ImportFromToml(table=node, dom=dom)
  CALL OK(IsBottomConstant(), "table: [bc] imported")

  node => NULL()
  DEALLOCATE (table)
END BLOCK

! Test 3: import the space condition [spaceBC]
BLOCK
  TYPE(FEDOF_) :: fedof, geofedof
  INTEGER(I4B) :: nodalValueType, nodeNum(20), nrow, ncol
  REAL(DFP) :: nodalValue(20, 2)

  CALL obj%ImportFromToml(dom=dom, tomlName="spaceBC", &
                          filename=tomlFileName)
  CALL obj%GetParam(nodalValueType=nodalValueType)
  CALL OK(nodalValueType .EQ. fevaropt%space, "space: nodalValueType")

  CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                         baseInterpolation="Lagrange", &
                         ipType=ipopt%Equidistance)
  CALL fedof%Initiate( &
    order=1_I4B, dom=dom, baseContinuity="H1", &
    baseInterpolation="Lagrange", isBrokenSpace=math%no, &
    ipType=ipopt%Equidistance, quadratureIsHomogeneous=math%yes, &
    quadratureType=[quadopt%GaussLegendre], &
    quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

  CALL obj%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 1, "space: nrow = 3, ncol = 1")
  CALL OK(ALL(ABS(nodalValue(1:3, 1) - [1.0_DFP, 2.0_DFP, 3.0_DFP]) &
              .LT. tol), "space: values")

  CALL obj%DEALLOCATE()
  CALL fedof%DEALLOCATE()
  CALL geofedof%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! True if obj is the constant condition of [bc]
FUNCTION IsBottomConstant() RESULT(ans)
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: nodalValueType
  INTEGER(I4B), ALLOCATABLE :: ids(:)

  CALL obj%GetParam(nodalValueType=nodalValueType)
  ids = obj%GetMeshID(dim=1_I4B)

  ans = obj%IsInitiated() .AND. (obj%GetDOFNo() .EQ. 2) &
        .AND. (nodalValueType .EQ. fevaropt%constant) &
        .AND. (.NOT. obj%IsUseFunction())
  IF (.NOT. ans) RETURN

  ans = ABS(obj%GetConstantNodalValue() - 20.0_DFP) .LT. tol
  ans = ans .AND. (SIZE(ids) .EQ. 1)
  IF (ans) ans = ids(1) .EQ. 1
END FUNCTION IsBottomConstant

END PROGRAM main
