!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Import normal and tangential conditions from a toml file
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The input is ImportFromToml_test_2.toml. The domain is square_3x2.h5.
!
! - [normalBC] has isNormal = true and no idof,
! - [tangentBC] has isTangent = true and idof = 0,
! - [plainBC] has neither, and no idof.
!
! The tests check that idof is 0 for the first two and 1 for the last,
! as with Initiate, and that ImportConstBCFromToml follows the same rule.
! The first import prints its table with printToml.

PROGRAM main
USE AbstractBC_Class, ONLY: TypeBCOpt
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(DirichletBC_) :: obj
LOGICAL(LGT) :: isNormal, isTangent

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

! Test 1: normal condition without idof
CALL obj%ImportFromToml(dom=dom, tomlName="normalBC", &
                        filename=tomlFileName, printToml=math%yes)
CALL obj%GetParam(isNormal=isNormal, isTangent=isTangent)
CALL OK(isNormal .AND. .NOT. isTangent, "normal: isNormal")
CALL OK(obj%GetDOFNo() .EQ. 0, "normal: idof is 0")

! Test 2: tangential condition with idof = 0
CALL obj%ImportFromToml(dom=dom, tomlName="tangentBC", &
                        filename=tomlFileName)
CALL obj%GetParam(isNormal=isNormal, isTangent=isTangent)
CALL OK(isTangent .AND. .NOT. isNormal, "tangent: isTangent")
CALL OK(obj%GetDOFNo() .EQ. 0, "tangent: idof is 0")

! Test 3: ordinary condition without idof
CALL obj%ImportFromToml(dom=dom, tomlName="plainBC", filename=tomlFileName)
CALL OK(obj%GetDOFNo() .EQ. TypeBCOpt%idof, "ordinary: default idof")

! Test 4: ImportConstBCFromToml follows the same rule
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node

  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, "normalBC", node)
  CALL obj%ImportConstBCFromToml(table=node, dom=dom)
  CALL OK(obj%GetDOFNo() .EQ. 0, "ImportConstBCFromToml: idof is 0")
  CALL OK(ABS(obj%GetConstantNodalValue() - 2.0_DFP) .LT. tol, &
          "ImportConstBCFromToml: value")
  node => NULL()
  DEALLOCATE (table)
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
