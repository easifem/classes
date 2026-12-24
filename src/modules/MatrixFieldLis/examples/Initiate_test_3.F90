!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Copy a LIS matrix field after the Dirichlet boundary condition
!
! A unit element matrix is assembled on both elements of square_3x2.h5
! into the matrix field a. Then ApplyDirichletBC(dbcPtrs=[1, 2]) is
! called on a.
!
! The matrix field b is initiated by copying a. It must have the same
! Dirichlet state: IsSubmatInitiated is true and there are two
! Dirichlet DOFs.
!
! Then 2 A is assembled into b, and ApplyDirichletBC() without dbcPtrs
! applies the stored Dirichlet DOFs again:
!
!- the row and column of node 1 become the identity, so b(1,5) = 0 and
!  b(1,1) = 1;
!- the other entries are kept, so b(5,5) = 4;
!- the submatrix is refilled from 2 A, so S x = 2 * [1, 2, 2, 1, 3, 3]
!  for x(i) = i.
!
! The copy also gets its own LIS matrix and LIS submatrix. They are
! used by ApplyDirichletBCToRHS and freed by DEALLOCATE.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_is_null
USE lis, ONLY: LIS_TRUE
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: rhs(6) = [1.0_DFP, 2.0_DFP, 2.0_DFP, 1.0_DFP, &
                                  3.0_DFP, 3.0_DFP]
!! S x for A of the unit element matrices and x(i) = i
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(LisOmpEngine_) :: lisEngine
TYPE(ScalarFieldLis_) :: x, y
TYPE(MatrixFieldLis_) :: a, b
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL y%Initiate(NAME="y", engine="LIS_OMP", fedof=fedof, &
                geofedof=geofedof)
DO ii = 1, 6
  CALL x%Set(globalNode=ii, islocal=math%yes, VALUE=REAL(ii, DFP))
END DO

CALL a%Initiate(obj2=x)
CALL Assemble(a, 1.0_DFP)
CALL a%ApplyDirichletBC(dbcPtrs=[1, 2])

! Test 1: the copy has the Dirichlet state of a
BLOCK
  CALL b%Initiate(obj2=a)
  CALL OK(b%IsSubmatInitiated(), "copy: IsSubmatInitiated")
  CALL OK(b%tdbcPtrs .EQ. 2, "copy: tdbcPtrs = 2")
  CALL OK(b%tsubIndices .EQ. a%tsubIndices, "copy: tsubIndices")
  CALL OK(lis_matrix_is_null(b%submat_lis_ptr) .EQ. LIS_FALSE, &
          "copy: LIS submatrix is created")
END BLOCK

! Test 2: ApplyDirichletBC() on the copy uses the stored dbcPtrs
BLOCK
  REAL(DFP) :: val

  CALL Assemble(b, 2.0_DFP)
  CALL b%ApplyDirichletBC()
  CALL b%Get(iNodeNum=1, jNodeNum=5, islocal=math%yes, idof=1, &
             jdof=1, VALUE=val)
  CALL OK(ABS(val) .LT. tol, "copy, stored DBC: (1,5) = 0")
  CALL b%Get(iNodeNum=1, jNodeNum=1, islocal=math%yes, idof=1, &
             jdof=1, VALUE=val)
  CALL OK(ABS(val - 1.0_DFP) .LT. tol, "copy, stored DBC: (1,1) = 1")
  CALL b%Get(iNodeNum=5, jNodeNum=5, islocal=math%yes, idof=1, &
             jdof=1, VALUE=val)
  CALL OK(ABS(val - 4.0_DFP) .LT. tol, "copy, stored DBC: (5,5) = 4")
END BLOCK

! Test 3: the submatrix of the copy is refilled from 2 A
BLOCK
  REAL(DFP) :: found(6)

  CALL y%Set(VALUE=0.0_DFP)
  CALL b%ApplyDirichletBCToRHS(x=x, y=y)
  DO ii = 1, 6
    CALL y%Get(VALUE=found(ii), globalNode=ii, islocal=math%yes)
  END DO
  CALL OK(ALL(ABS(found - 2.0_DFP * rhs) .LT. tol), &
          "copy, stored DBC: S x with S of 2 A")
END BLOCK

! Test 4: DEALLOCATE frees the LIS submatrix of the copy
BLOCK
  CALL b%DEALLOCATE()
  CALL OK(lis_matrix_is_null(b%submat_lis_ptr) .EQ. LIS_TRUE, &
          "copy, DEALLOCATE: submat_lis_ptr")
  CALL OK(.NOT. b%IsSubmatInitiated(), &
          "copy, DEALLOCATE: IsSubmatInitiated is false")
END BLOCK

CALL a%DEALLOCATE()
CALL y%DEALLOCATE()
CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()

CONTAINS

! Assemble s times a unit element matrix on both elements
SUBROUTINE Assemble(mat, s)
  TYPE(MatrixFieldLis_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: s

  REAL(DFP) :: ke(4, 4)

  ke = 1.0_DFP
  CALL mat%Set(VALUE=0.0_DFP)
  CALL mat%Set(globalNode=[1, 5, 6, 4], islocal=math%yes, VALUE=ke, &
               storageFMT=TypeFieldOpt%storageFormatDOF, scale=s, &
               addContribution=math%yes)
  CALL mat%Set(globalNode=[5, 2, 3, 6], islocal=math%yes, VALUE=ke, &
               storageFMT=TypeFieldOpt%storageFormatDOF, scale=s, &
               addContribution=math%yes)
END SUBROUTINE Assemble

END PROGRAM main
