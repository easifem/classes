!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a constant boundary condition from a toml table
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The input is the table [constBC] of ImportFromToml_test_1.toml: value 7,
! idof 1, right edge (line 2) of square_3x2.h5. The table also has
! nodalValueType = "Space".
!
! ImportConstBCFromToml reads only name, idof, isNormal, isTangent,
! boundary and value. It always makes a constant condition.
!
! The tests check that:
!
! - the object is initiated, with idof 1 and value 7,
! - the nodal value type is constant, although the table says Space,
! - the boundary mesh id is line 2.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(DirichletBC_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

CALL GetValue(table=table, filename=tomlFileName)
node => NULL()
CALL toml_get(table, "constBC", node)

CALL obj%ImportConstBCFromToml(table=node, dom=dom)

! Test 1: initiated, idof and value
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetDOFNo() .EQ. 1, "idof")
  CALL OK(ABS(obj%GetConstantNodalValue() - 7.0_DFP) .LT. tol, "value")
END BLOCK

! Test 2: the nodal value type is constant
BLOCK
  INTEGER(I4B) :: nodalValueType
  CALL obj%GetParam(nodalValueType=nodalValueType)
  CALL OK(nodalValueType .EQ. fevaropt%constant, &
          "nodalValueType is constant")
  CALL OK(.NOT. obj%IsUseFunction(), "no user function")
END BLOCK

! Test 3: boundary mesh id
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ids(:)
  ids = obj%GetMeshID(dim=1_I4B)
  CALL OK(SIZE(ids) .EQ. 1, "one line mesh id")
  IF (SIZE(ids) .EQ. 1) CALL OK(ids(1) .EQ. 2, "line mesh id is 2")
END BLOCK

node => NULL()
DEALLOCATE (table)
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
