!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a OneDimDomain from a toml_table
!
! ImportFromToml(table) reads the keys domain, totalElements and
! elemLength of a toml_table. This test parses
! ImportFromToml_test_1.toml, takes its table [onedimDomain1]:
!
! [onedimDomain1]
! domain = [0.0, 2.0]
! totalElements = 4
!
! and passes it to ImportFromToml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename=filename)
node => NULL()
CALL toml_get(table, "onedimDomain1", node)

! Test 1: the table is found
BLOCK
  CALL OK(ASSOCIATED(node), "ImportFromToml: table found")
END BLOCK

! Test 2: the domain is read from the table
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: want(5)
  LOGICAL(LGT) :: isok

  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%GetTotalElements() .EQ. 4, &
          "ImportFromToml: totalElements")
  want = [0.0_DFP, 0.5_DFP, 1.0_DFP, 1.5_DFP, 2.0_DFP]
  isok = .TRUE.
  DO ii = 1, 5
    isok = isok .AND. &
           ABS(obj%GetNodeCoord(globalNode=ii) - want(ii)) .LT. tol
  END DO
  CALL OK(isok, "ImportFromToml: node coordinates")
END BLOCK

CALL obj%DEALLOCATE()
node => NULL()
DEALLOCATE (table)
END PROGRAM main
