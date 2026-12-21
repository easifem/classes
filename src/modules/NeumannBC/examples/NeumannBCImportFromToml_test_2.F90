!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Import lists of Neumann conditions into allocated lists
!
! The input is NeumannBCImportFromToml_test_2.toml. It has the arrays
! `nbc` (2 entries) and `cnbc` (1 entry) on the domain square_3x2.h5.
!
! The tests check for NeumannBCImportFromToml and
! ConstNeumannBCImportFromToml that:
!
! - a missing array leaves an allocated list as it is,
! - an array is read into a list that is allocated, also when one of its
!   entries is already associated: the target is reused, and the list of
!   the boundary faces is set,
! - NeumannBCDeallocate frees the two types of targets.
!
! The first import of each routine prints its array with printToml.
! Run the test with a leak checker to check the last point fully.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ConstNeumannBC_Class, ONLY: ConstNeumannBC_
USE ConstNeumannBC_Class, ONLY: ConstNeumannBCImportFromToml
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE NeumannBC_Class, ONLY: NeumannBC_
USE NeumannBC_Class, ONLY: NeumannBCDeallocate
USE NeumannBC_Class, ONLY: NeumannBCImportFromToml
USE NeumannBC_Class, ONLY: NeumannBCPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "NeumannBCImportFromToml_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(NeumannBCPointer_), ALLOCATABLE :: nbc(:)
CLASS(NeumannBC_), POINTER :: old

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

! Test 1: NeumannBC_
BLOCK
  ALLOCATE (nbc(2))
  ALLOCATE (NeumannBC_ :: nbc(2)%ptr)
  old => nbc(2)%ptr

  CALL NeumannBCImportFromToml(obj=nbc, dom=dom, tomlName="missing", &
                               filename=tomlFileName)
  CALL OK(SIZE(nbc) .EQ. 2 .AND. .NOT. ASSOCIATED(nbc(1)%ptr) &
          .AND. ASSOCIATED(nbc(2)%ptr, old), "general: missing array")

  CALL NeumannBCImportFromToml(obj=nbc, dom=dom, tomlName="nbc", &
                               filename=tomlFileName, printToml=math%yes)
  CALL OK(ASSOCIATED(nbc(2)%ptr, old), "general: target is reused")
  CALL OK(HasValue(1, 1.0_DFP) .AND. HasValue(2, 2.0_DFP), &
          "general: values")
  CALL OK(nbc(1)%ptr%GetTotalElemToFace() .EQ. 2 .AND. &
          nbc(2)%ptr%GetTotalElemToFace() .EQ. 1, "general: faces")

  CALL NeumannBCDeallocate(nbc)
  CALL OK(.NOT. ALLOCATED(nbc), "general: deallocated")
END BLOCK

! Test 2: ConstNeumannBC_
BLOCK
  ALLOCATE (nbc(1))
  ALLOCATE (ConstNeumannBC_ :: nbc(1)%ptr)
  old => nbc(1)%ptr

  CALL ConstNeumannBCImportFromToml( &
    obj=nbc, dom=dom, tomlName="missing", filename=tomlFileName)
  CALL OK(SIZE(nbc) .EQ. 1 .AND. ASSOCIATED(nbc(1)%ptr, old), &
          "constant: missing array")

  CALL ConstNeumannBCImportFromToml( &
    obj=nbc, dom=dom, tomlName="cnbc", filename=tomlFileName, &
    printToml=math%yes)
  CALL OK(ASSOCIATED(nbc(1)%ptr, old), "constant: target is reused")
  CALL OK(HasValue(1, 4.0_DFP), "constant: value")
  CALL OK(nbc(1)%ptr%GetTotalElemToFace() .EQ. 2, "constant: faces")

  CALL NeumannBCDeallocate(nbc)
  CALL OK(.NOT. ALLOCATED(nbc), "constant: deallocated")
END BLOCK

old => NULL()
CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                   HasValue
!----------------------------------------------------------------------------

! True if entry ii of nbc has the constant value given in the toml file
FUNCTION HasValue(ii, val) RESULT(ans)
  INTEGER, INTENT(IN) :: ii
  REAL(DFP), INTENT(IN) :: val
  LOGICAL :: ans

  ans = ABS(nbc(ii)%ptr%GetConstantNodalValue() - val) .LT. tol
END FUNCTION HasValue

END PROGRAM main
