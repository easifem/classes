!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Export and import a LIS block matrix field after the Dirichlet
!   boundary condition
!
! A unit element matrix is assembled on both elements of square_3x2.h5
! into the matrix field a. ApplyDirichletBC(dbcPtrs=[1, 2]) stores the
! Dirichlet columns of A in the submatrix S, then changes A.
!
! Export writes a to the group "/K" of an HDF5 file, with the Dirichlet
! DOFs and the values of S. Import reads it into the matrix field b.
!
!- b has the Dirichlet state of a: IsSubmatInitiated is true and there
!  are two Dirichlet DOFs.
!- ApplyDirichletBCToRHS gives S x = [1, 2, 2, 1, 3, 3] for x(i) = i,
!  as for a.
!- After 2 A is assembled into b, ApplyDirichletBC() uses the stored
!  Dirichlet DOFs: b(1,5) = 0, b(1,1) = 1, and S x is doubled.
!
! The imported field also gets its own LIS submatrix. DEALLOCATE frees
! it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_is_null
USE lis, ONLY: LIS_TRUE
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockMatrixFieldLis_test.toml"
CHARACTER(*), PARAMETER :: filename = "./Export_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: rhs(6) = [1.0_DFP, 2.0_DFP, 2.0_DFP, 1.0_DFP, &
                                  3.0_DFP, 3.0_DFP]
!! S x for A of the unit element matrices and x(i) = i
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(LisOmpEngine_) :: lisEngine
TYPE(ScalarFieldLis_) :: x, y
TYPE(BlockMatrixFieldLis_) :: a, b
TYPE(HDF5File_) :: h5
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

CALL h5%Initiate(filename=filename, mode="NEW")
CALL h5%OPEN()
CALL a%Export(hdf5=h5, group="/K")
CALL h5%DEALLOCATE()

CALL h5%Initiate(filename=filename, mode="READ")
CALL h5%OPEN()
CALL b%Import(hdf5=h5, group="/K", rowFedof=fedof, rowGeoFedof=geofedof)
CALL h5%DEALLOCATE()

! Test 1: the imported field has the Dirichlet state of a
BLOCK
  CALL OK(b%IsSubmatInitiated(), "Import: IsSubmatInitiated")
  CALL OK(b%tdbcPtrs .EQ. 2, "Import: tdbcPtrs = 2")
  CALL OK(b%tsubIndices .EQ. a%tsubIndices, "Import: tsubIndices")
  CALL OK(lis_matrix_is_null(b%submat_lis_ptr) .EQ. LIS_FALSE, &
          "Import: LIS submatrix is created")
END BLOCK

! Test 2: the imported submatrix gives the RHS correction of a
BLOCK
  CALL y%Set(VALUE=0.0_DFP)
  CALL b%ApplyDirichletBCToRHS(x=x, y=y)
  CALL OK(ALL(ABS(GetValues(y) - rhs) .LT. tol), "Import: S x")
END BLOCK

! Test 3: ApplyDirichletBC() uses the imported Dirichlet DOFs
BLOCK
  REAL(DFP) :: val

  CALL Assemble(b, 2.0_DFP)
  CALL b%ApplyDirichletBC()
  CALL b%Get(iNodeNum=1, jNodeNum=5, islocal=math%yes, idof=1, &
             jdof=1, VALUE=val)
  CALL OK(ABS(val) .LT. tol, "Import, stored DBC: (1,5) = 0")
  CALL b%Get(iNodeNum=1, jNodeNum=1, islocal=math%yes, idof=1, &
             jdof=1, VALUE=val)
  CALL OK(ABS(val - 1.0_DFP) .LT. tol, "Import, stored DBC: (1,1) = 1")
  CALL y%Set(VALUE=0.0_DFP)
  CALL b%ApplyDirichletBCToRHS(x=x, y=y)
  CALL OK(ALL(ABS(GetValues(y) - 2.0_DFP * rhs) .LT. tol), &
          "Import, stored DBC: S x with S of 2 A")
END BLOCK

! Test 4: DEALLOCATE frees the LIS submatrix
BLOCK
  CALL b%DEALLOCATE()
  CALL OK(lis_matrix_is_null(b%submat_lis_ptr) .EQ. LIS_TRUE, &
          "DEALLOCATE: submat_lis_ptr is null")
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
  TYPE(BlockMatrixFieldLis_), INTENT(INOUT) :: mat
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

! Values of a field at the nodes 1, ..., 6
FUNCTION GetValues(fld) RESULT(ans)
  TYPE(ScalarFieldLis_), INTENT(INOUT) :: fld
  REAL(DFP) :: ans(6)

  INTEGER(I4B) :: jj

  DO jj = 1, 6
    CALL fld%Get(VALUE=ans(jj), globalNode=jj, islocal=math%yes)
  END DO
END FUNCTION GetValues

END PROGRAM main
