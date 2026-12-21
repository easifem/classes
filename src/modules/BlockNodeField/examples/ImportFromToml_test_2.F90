!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Import a block node field from a toml file, many domains
!
! The input is u of ImportFromToml_test_1.toml. V and P have their own
! domain, dom1 and dom2. Both are read from the same mesh file. V has 15
! DOFs and two space components, P has 6 DOFs, so u has 36 values.

PROGRAM main
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractDomain_Class, ONLY: AbstractDomainPointer_
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
TYPE(FEDomain_), TARGET :: dom1, dom2
TYPE(AbstractDomainPointer_) :: dom(2)
TYPE(FEDOFPointer_), ALLOCATABLE :: fedof(:), geofedof(:)
TYPE(BlockNodeField_) :: u

CALL e%SetQuietMode(math%yes)
CALL dom1%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL dom2%ImportFromToml(filename=tomlFileName, tomlName="domain")
dom(1)%ptr => dom1
dom(2)%ptr => dom2

CALL u%ImportFromToml(tomlName="u", fedof=fedof, geofedof=geofedof, &
                      dom=dom, filename=tomlFileName)

! Test 1: layout of the field
BLOCK
  CALL OK(u%IsInitiated(), "ImportFromToml: IsInitiated")
  CALL OK(ALL(u%dof_tNodes .EQ. [15, 6]), "ImportFromToml: tNodes")
  CALL OK(u%SIZE() .EQ. 36, "ImportFromToml: size")
END BLOCK

! Test 2: each FEDOF is on its own domain
BLOCK
  CLASS(AbstractDomain_), POINTER :: domptr

  domptr => fedof(1)%ptr%GetDomainPointer()
  CALL OK(ASSOCIATED(domptr, dom1), "ImportFromToml: domain of V")
  domptr => fedof(2)%ptr%GetDomainPointer()
  CALL OK(ASSOCIATED(domptr, dom2), "ImportFromToml: domain of P")
END BLOCK

CALL u%DEALLOCATE()
CALL FreeFEDOF(fedof)
CALL FreeFEDOF(geofedof)
CALL dom1%DEALLOCATE()
CALL dom2%DEALLOCATE()

CONTAINS

! free the FEDOFs that ImportFromToml allocated
SUBROUTINE FreeFEDOF(obj)
  TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)

  INTEGER(I4B) :: ii

  DO ii = 1, SIZE(obj)
    CALL obj(ii)%ptr%DEALLOCATE()
    DEALLOCATE (obj(ii)%ptr)
  END DO
  DEALLOCATE (obj)
END SUBROUTINE FreeFEDOF
END PROGRAM main
