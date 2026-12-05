!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Import zero Dirichlet boundary conditions from a toml file
!
! Imports the array `zeroDBC` with two entries: the bottom edge
! (nodes 1, 5, 2) and the right edge (nodes 2, 3) of square_3x2.h5.
! The entries have no `value`.
!
! The tests check that:
!
! - two conditions of type ZeroDirichletBC_ are imported,
! - the constant value of each condition is zero,
! - ApplyDirichletBC sets u to zero at nodes 1, 2, 3 and 5 only,
! - the conditions have five Dirichlet indices, node 2 counted twice,
! - a missing array gives a list of size zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBCDeallocate
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE ZeroDirichletBC_Class, ONLY: ZeroDirichletBC_
USE ZeroDirichletBC_Class, ONLY: ZeroDirichletBCImportFromToml
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "ZeroDirichletBCImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(DirichletBCPointer_), ALLOCATABLE :: dbc(:), noDBC(:)
REAL(DFP) :: found(6), want(6)
INTEGER(I4B) :: tsize, ii
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL ZeroDirichletBCImportFromToml(obj=dbc, dom=dom, tomlName="zeroDBC", &
                                   filename=tomlFileName)

! Test 1: two conditions of type ZeroDirichletBC_
BLOCK
  isok = SIZE(dbc) .EQ. 2
  DO ii = 1, SIZE(dbc)
    isok = isok .AND. ASSOCIATED(dbc(ii)%ptr)
    IF (.NOT. isok) EXIT
    SELECT TYPE (ptr => dbc(ii)%ptr)
    TYPE IS (ZeroDirichletBC_)
    CLASS DEFAULT
      isok = .FALSE.
    END SELECT
  END DO
  CALL OK(isok, "two ZeroDirichletBC_ imported")
END BLOCK

! Test 2: the constant value of each condition is zero
BLOCK
  isok = .TRUE.
  DO ii = 1, SIZE(dbc)
    isok = isok .AND. (ABS(dbc(ii)%ptr%GetConstantNodalValue()) .LT. tol)
  END DO
  CALL OK(isok, "constant value is zero")
END BLOCK

! Test 3: ApplyDirichletBC sets zero at the boundary nodes only
BLOCK
  CALL u%Set(VALUE=3.0_DFP)
  CALL u%ApplyDirichletBC(dbc=dbc, times=math%zero)
  CALL u%Get(VALUE=found, tsize=tsize)
  want = [0.0_DFP, 0.0_DFP, 0.0_DFP, 3.0_DFP, 0.0_DFP, 3.0_DFP]
  CALL OK(ALL(ABS(found - want) .LT. tol), "ApplyDirichletBC")
END BLOCK

! Test 4: number of Dirichlet indices, node 2 counted twice
BLOCK
  tsize = u%GetTotalDirichletBCIndex(dbc=dbc)
  CALL OK(tsize .EQ. 5, "GetTotalDirichletBCIndex")
END BLOCK

! Test 5: a missing array gives a list of size zero
BLOCK
  CALL ZeroDirichletBCImportFromToml(obj=noDBC, dom=dom, &
                                     tomlName="missingDBC", &
                                     filename=tomlFileName)
  CALL OK(SIZE(noDBC) .EQ. 0, "missing array")
END BLOCK

CALL DirichletBCDeallocate(dbc)
CALL DirichletBCDeallocate(noDBC)
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
