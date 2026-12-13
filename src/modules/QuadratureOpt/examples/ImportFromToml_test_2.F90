!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a QuadratureOpt from a toml_table
!
! ImportFromToml(table) reads the keys of a toml_table. This test
! parses ImportFromToml_test_1.toml, takes its table [quadOpt1]:
!
! [quadOpt1]
! isHomogeneous = true
! quadratureType = "GaussLegendreLobatto"
! order = 2
!
! and passes it to ImportFromToml with the reference element.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename=filename)
node => NULL()
CALL toml_get(table, "quadOpt1", node)

! Test 1: the table is found
BLOCK
  CALL OK(ASSOCIATED(node), "ImportFromToml: table found")
END BLOCK

! Test 2: the keys of the table and the arguments
BLOCK
  INTEGER(I4B) :: qt(3), order(3), nsd, topoType
  REAL(DFP) :: xij(1, 2)

  xij(1, :) = [-1.0_DFP, 1.0_DFP]
  CALL obj%ImportFromToml(table=node, topoType=elemopt%line, nsd=1, &
                          xidim=1, refelemDomain="B", refelemCoord=xij)
  CALL obj%GetParam(quadratureType=qt, order=order, nsd=nsd, &
                    topoType=topoType)
  CALL OK(ALL(qt .EQ. ipopt%GaussLegendreLobatto), &
          "ImportFromToml: quadratureType")
  CALL OK(ALL(order .EQ. 2), "ImportFromToml: order")
  CALL OK(nsd .EQ. 1, "ImportFromToml: nsd from argument")
  CALL OK(topoType .EQ. elemopt%line, &
          "ImportFromToml: topoType from argument")
END BLOCK

CALL obj%DEALLOCATE()
node => NULL()
DEALLOCATE (table)
END PROGRAM main
