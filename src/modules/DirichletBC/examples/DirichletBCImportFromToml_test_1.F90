!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Import a list of Dirichlet boundary conditions from toml
!
! Imports the array `dbc` of DirichletBCImportFromToml_test_1.toml.
! It has two constant conditions: u = 1 on the bottom edge (nodes 1, 5,
! 2) and u = 2 on the right edge (nodes 2, 3) of square_3x2.h5.
!
! The tests check that:
!
! - the file version gives two conditions of type DirichletBC_,
! - each condition has the value and the nodal value type of its table,
! - ApplyDirichletBC sets u at nodes 1, 2, 3 and 5 only,
! - the table version fills a list that is allocated before the call,
! - a missing array gives a list of size zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCDeallocate
USE DirichletBC_Class, ONLY: DirichletBCImportFromToml
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "DirichletBCImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: values(2) = [1.0_DFP, 2.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(DirichletBCPointer_), ALLOCATABLE :: dbc(:)
REAL(DFP) :: found(6), want(6)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Import from the file; dbc is not allocated, so it gets size two
CALL DirichletBCImportFromToml(obj=dbc, dom=dom, tomlName="dbc", &
                               filename=tomlFileName)

! Test 1: two conditions of type DirichletBC_
BLOCK
  CALL OK(IsDirichletList(dbc), "file: two DirichletBC_ imported")
END BLOCK

! Test 2: value, idof and nodal value type of each condition
BLOCK
  CALL OK(HasValues(dbc), "file: value, idof and nodalValueType")
END BLOCK

! Test 3: ApplyDirichletBC sets the boundary nodes only
BLOCK
  CALL u%Set(VALUE=9.0_DFP)
  CALL u%ApplyDirichletBC(dbc=dbc, times=math%zero)
  CALL u%Get(VALUE=found, tsize=tsize)
  want = [1.0_DFP, 2.0_DFP, 2.0_DFP, 9.0_DFP, 1.0_DFP, 9.0_DFP]
  CALL OK(ALL(ABS(found - want) .LT. tol), "file: ApplyDirichletBC")
END BLOCK

CALL DirichletBCDeallocate(dbc)

! Test 4: the table version fills a list allocated before the call
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  CALL GetValue(table=table, filename=tomlFileName)
  ALLOCATE (dbc(2))
  CALL DirichletBCImportFromToml(obj=dbc, table=table, dom=dom, &
                                 tomlName="dbc")
  CALL OK(IsDirichletList(dbc) .AND. HasValues(dbc), &
          "table: preallocated list")
  CALL DirichletBCDeallocate(dbc)
  DEALLOCATE (table)
END BLOCK

! Test 5: a missing array gives a list of size zero
BLOCK
  CALL DirichletBCImportFromToml(obj=dbc, dom=dom, &
                                 tomlName="missingDBC", &
                                 filename=tomlFileName)
  CALL OK(SIZE(dbc) .EQ. 0, "missing array")
  CALL DirichletBCDeallocate(dbc)
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                            IsDirichletList
!----------------------------------------------------------------------------

! True if the list has two associated entries of type DirichletBC_
FUNCTION IsDirichletList(bc) RESULT(ans)
  TYPE(DirichletBCPointer_), INTENT(IN) :: bc(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii

  ans = SIZE(bc) .EQ. 2
  DO ii = 1, SIZE(bc)
    ans = ans .AND. ASSOCIATED(bc(ii)%ptr)
    IF (.NOT. ans) RETURN
    SELECT TYPE (ptr => bc(ii)%ptr)
    TYPE IS (DirichletBC_)
    CLASS DEFAULT
      ans = .FALSE.
    END SELECT
  END DO
END FUNCTION IsDirichletList

!----------------------------------------------------------------------------
!                                                                  HasValues
!----------------------------------------------------------------------------

! True if each entry is constant and has the value of its table
FUNCTION HasValues(bc) RESULT(ans)
  TYPE(DirichletBCPointer_), INTENT(IN) :: bc(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii, idof, nodalValueType

  ans = SIZE(bc) .EQ. 2
  DO ii = 1, SIZE(bc)
    CALL bc(ii)%ptr%GetParam(idof=idof, nodalValueType=nodalValueType)
    ans = ans .AND. (idof .EQ. 1) &
          .AND. (nodalValueType .EQ. TypeFieldOpt%constant) &
          .AND. (ABS(bc(ii)%ptr%GetConstantNodalValue() - values(ii)) &
                 .LT. tol)
  END DO
END FUNCTION HasValues

END PROGRAM main
