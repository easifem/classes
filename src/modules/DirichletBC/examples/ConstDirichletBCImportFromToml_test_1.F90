!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Import a list of constant Dirichlet conditions from toml
!
! Imports the array `cdbc` of ConstDirichletBCImportFromToml_test_1.toml.
! Its entries have no `nodalValueType`: u = 4 on the bottom edge (nodes
! 1, 5, 2) and u = 5 on the right edge (nodes 2, 3) of square_3x2.h5.
! The result is a list of DirichletBCPointer_ whose entries are
! ConstDirichletBC_.
!
! The tests check that:
!
! - the file version gives two conditions of type ConstDirichletBC_,
! - each condition is constant and has the value of its table,
! - ApplyDirichletBC sets u at nodes 1, 2, 3 and 5 only,
! - the table version gives the same list,
! - a missing array gives a list of size zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ConstDirichletBC_Class, ONLY: ConstDirichletBC_
USE ConstDirichletBC_Class, ONLY: ConstDirichletBCImportFromToml
USE DirichletBC_Class, ONLY: DirichletBCDeallocate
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
                           "ConstDirichletBCImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: values(2) = [4.0_DFP, 5.0_DFP]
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

CALL ConstDirichletBCImportFromToml(obj=dbc, dom=dom, tomlName="cdbc", &
                                    filename=tomlFileName)

! Test 1: two conditions of type ConstDirichletBC_
BLOCK
  CALL OK(IsConstList(dbc), "file: two ConstDirichletBC_ imported")
END BLOCK

! Test 2: constant nodal value type and the value of each table
BLOCK
  CALL OK(HasValues(dbc), "file: nodalValueType and value")
END BLOCK

! Test 3: ApplyDirichletBC sets the boundary nodes only
BLOCK
  CALL u%Set(VALUE=9.0_DFP)
  CALL u%ApplyDirichletBC(dbc=dbc, times=math%zero)
  CALL u%Get(VALUE=found, tsize=tsize)
  want = [4.0_DFP, 5.0_DFP, 5.0_DFP, 9.0_DFP, 4.0_DFP, 9.0_DFP]
  CALL OK(ALL(ABS(found - want) .LT. tol), "file: ApplyDirichletBC")
END BLOCK

CALL DirichletBCDeallocate(dbc)

! Test 4: the table version gives the same list
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  CALL GetValue(table=table, filename=tomlFileName)
  CALL ConstDirichletBCImportFromToml(obj=dbc, table=table, dom=dom, &
                                      tomlName="cdbc")
  CALL OK(IsConstList(dbc) .AND. HasValues(dbc), "table: same list")
  CALL DirichletBCDeallocate(dbc)
  DEALLOCATE (table)
END BLOCK

! Test 5: a missing array gives a list of size zero
BLOCK
  CALL ConstDirichletBCImportFromToml(obj=dbc, dom=dom, &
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
!                                                                IsConstList
!----------------------------------------------------------------------------

! True if the list has two associated entries of type ConstDirichletBC_
FUNCTION IsConstList(bc) RESULT(ans)
  TYPE(DirichletBCPointer_), INTENT(IN) :: bc(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii

  ans = SIZE(bc) .EQ. 2
  DO ii = 1, SIZE(bc)
    ans = ans .AND. ASSOCIATED(bc(ii)%ptr)
    IF (.NOT. ans) RETURN
    SELECT TYPE (ptr => bc(ii)%ptr)
    TYPE IS (ConstDirichletBC_)
    CLASS DEFAULT
      ans = .FALSE.
    END SELECT
  END DO
END FUNCTION IsConstList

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
