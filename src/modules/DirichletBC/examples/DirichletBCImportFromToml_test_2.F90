!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Import lists of Dirichlet conditions into allocated lists
!
! The input is DirichletBCImportFromToml_test_2.toml. It has the arrays
! `dbc` (2 entries), `cdbc` (1 entry) and `zdbc` (1 entry) on the domain
! square_3x2.h5.
!
! The tests check for DirichletBCImportFromToml,
! ConstDirichletBCImportFromToml and ZeroDirichletBCImportFromToml that:
!
! - a missing array leaves an allocated list as it is,
! - an array is read into a list that is allocated, also when one of its
!   entries is already associated: the target is reused,
! - DirichletBCDeallocate frees the three types of targets.
!
! The first import of each routine prints its array with printToml.
! Run the test with a leak checker to check the last point fully.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ConstDirichletBC_Class, ONLY: ConstDirichletBC_
USE ConstDirichletBC_Class, ONLY: ConstDirichletBCImportFromToml
USE DirichletBC_Class, ONLY: DirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCDeallocate
USE DirichletBC_Class, ONLY: DirichletBCImportFromToml
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE ZeroDirichletBC_Class, ONLY: ZeroDirichletBC_
USE ZeroDirichletBC_Class, ONLY: ZeroDirichletBCImportFromToml
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "DirichletBCImportFromToml_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(DirichletBCPointer_), ALLOCATABLE :: dbc(:)
CLASS(DirichletBC_), POINTER :: old

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

! Test 1: DirichletBC_
BLOCK
  ALLOCATE (dbc(2))
  ALLOCATE (DirichletBC_ :: dbc(2)%ptr)
  old => dbc(2)%ptr

  CALL DirichletBCImportFromToml(obj=dbc, dom=dom, tomlName="missing", &
                                 filename=tomlFileName)
  CALL OK(SIZE(dbc) .EQ. 2 .AND. .NOT. ASSOCIATED(dbc(1)%ptr) &
          .AND. ASSOCIATED(dbc(2)%ptr, old), "general: missing array")

  CALL DirichletBCImportFromToml(obj=dbc, dom=dom, tomlName="dbc", &
                                 filename=tomlFileName, printToml=math%yes)
  CALL OK(ASSOCIATED(dbc(2)%ptr, old), "general: target is reused")
  CALL OK(HasValue(1, 1.0_DFP) .AND. HasValue(2, 2.0_DFP), &
          "general: values")

  CALL DirichletBCDeallocate(dbc)
  CALL OK(.NOT. ALLOCATED(dbc), "general: deallocated")
END BLOCK

! Test 2: ConstDirichletBC_
BLOCK
  ALLOCATE (dbc(1))
  ALLOCATE (ConstDirichletBC_ :: dbc(1)%ptr)
  old => dbc(1)%ptr

  CALL ConstDirichletBCImportFromToml( &
    obj=dbc, dom=dom, tomlName="missing", filename=tomlFileName)
  CALL OK(SIZE(dbc) .EQ. 1 .AND. ASSOCIATED(dbc(1)%ptr, old), &
          "constant: missing array")

  CALL ConstDirichletBCImportFromToml( &
    obj=dbc, dom=dom, tomlName="cdbc", filename=tomlFileName, &
    printToml=math%yes)
  CALL OK(ASSOCIATED(dbc(1)%ptr, old), "constant: target is reused")
  CALL OK(HasValue(1, 4.0_DFP), "constant: value")

  CALL DirichletBCDeallocate(dbc)
  CALL OK(.NOT. ALLOCATED(dbc), "constant: deallocated")
END BLOCK

! Test 3: ZeroDirichletBC_
BLOCK
  ALLOCATE (dbc(1))
  ALLOCATE (ZeroDirichletBC_ :: dbc(1)%ptr)
  old => dbc(1)%ptr

  CALL ZeroDirichletBCImportFromToml( &
    obj=dbc, dom=dom, tomlName="missing", filename=tomlFileName)
  CALL OK(SIZE(dbc) .EQ. 1 .AND. ASSOCIATED(dbc(1)%ptr, old), &
          "zero: missing array")

  CALL ZeroDirichletBCImportFromToml( &
    obj=dbc, dom=dom, tomlName="zdbc", filename=tomlFileName, &
    printToml=math%yes)
  CALL OK(ASSOCIATED(dbc(1)%ptr, old), "zero: target is reused")
  CALL OK(HasValue(1, math%zero), "zero: value")

  CALL DirichletBCDeallocate(dbc)
  CALL OK(.NOT. ALLOCATED(dbc), "zero: deallocated")
END BLOCK

old => NULL()
CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                   HasValue
!----------------------------------------------------------------------------

! True if entry ii of dbc has the constant value given in the toml file
FUNCTION HasValue(ii, val) RESULT(ans)
  INTEGER, INTENT(IN) :: ii
  REAL(DFP), INTENT(IN) :: val
  LOGICAL :: ans

  ans = ABS(dbc(ii)%ptr%GetConstantNodalValue() - val) .LT. tol
END FUNCTION HasValue

END PROGRAM main
