!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Import the Dirichlet state, and import a rectangle matrix
!
! The scalar fields u1 and u2 are imported from Import_test_3.toml. The
! mesh square_3x2.h5 has two Quadrangle4 elements and six nodes.
!
!- u1 has a broken space of order 1, so it has 8 DOFs.
!- u2 has a continuous space of order 1, so it has 6 DOFs.
!
! Test 1 makes a 6 x 6 matrix K from u2 with the values 1, 2, ..., nnz.
! It applies the Dirichlet condition to the DOFs 1 and 2 and exports K.
! Import also restores the submatrix S of the Dirichlet columns. So
! ApplyDirichletBCToRHS gives the same y = S x for both fields.
!
! Test 2 makes the 8 x 6 matrix of y = A x with y = u1 and x = u2. Export
! writes the physical variables of the rows to "ivar" and those of the
! columns to "jvar". Import gives the same matrix, with one FEDOF pointer
! for the rows and one for the columns.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixField_Class, ONLY: BlockMatrixField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "Import_test_3.toml"
CHARACTER(*), PARAMETER :: filename = "./Import_test_3.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: u1fedof, u2fedof, u1geofedof, u2geofedof
TYPE(ScalarField_) :: u1, u2
TYPE(HDF5File_) :: h5

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u1%ImportFromToml(fedof=u1fedof, geofedof=u1geofedof, dom=dom, &
                       filename=tomlFileName, tomlName="u1")
CALL u2%ImportFromToml(fedof=u2fedof, geofedof=u2geofedof, dom=dom, &
                       filename=tomlFileName, tomlName="u2")

! Test 1: the Dirichlet state is restored
BLOCK
  TYPE(BlockMatrixField_) :: obj, obj2
  TYPE(ScalarField_) :: x, y, y2
  REAL(DFP) :: v1(6), v2(6)
  INTEGER(I4B) :: ii

  CALL x%Initiate(obj2=u2)
  CALL y%Initiate(obj2=u2)
  CALL y2%Initiate(obj2=u2)
  CALL obj%Initiate(obj2=u2)
  DO ii = 1, SIZE(obj%mat%A)
    obj%mat%A(ii) = REAL(ii, DFP)
  END DO
  CALL obj%ApplyDirichletBC(dbcPtrs=[1, 2])

  CALL h5%Initiate(filename=filename, mode="NEW")
  CALL h5%OPEN()
  CALL obj%Export(hdf5=h5, group="/K")
  CALL h5%DEALLOCATE()

  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  CALL obj2%Import(hdf5=h5, group="/K", rowFedof=u2fedof, &
                   rowGeoFedof=u2geofedof)
  CALL h5%DEALLOCATE()

  CALL OK(obj2%IsSubmatInitiated(), "Dirichlet: IsSubmatInitiated")
  CALL OK(obj2%tdbcPtrs .EQ. 2, "Dirichlet: tdbcPtrs = 2")
  CALL OK(ALL(obj2%dbcPtrs(1:2) .EQ. [1, 2]), "Dirichlet: dbcPtrs")

  CALL x%Set(VALUE=1.0_DFP)
  CALL obj%ApplyDirichletBCToRHS(x=x, y=y)
  CALL obj2%ApplyDirichletBCToRHS(x=x, y=y2)
  DO ii = 1, 6
    CALL y%Get(VALUE=v1(ii), globalNode=ii, islocal=math%yes)
    CALL y2%Get(VALUE=v2(ii), globalNode=ii, islocal=math%yes)
  END DO
  CALL OK(MAXVAL(ABS(v1)) .GT. 1.0_DFP, "Dirichlet: S x is not zero")
  CALL OK(ALL(ABS(v1 - v2) .LT. tol), "Dirichlet: same S x")

  CALL obj2%DEALLOCATE()
  CALL obj%DEALLOCATE()
  CALL y2%DEALLOCATE()
  CALL y%DEALLOCATE()
  CALL x%DEALLOCATE()
END BLOCK

! Test 2: rectangle matrix
BLOCK
  TYPE(BlockMatrixField_) :: obj, obj2
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  CALL obj%Initiate(rowObj=u1, colObj=u2)
  DO ii = 1, SIZE(obj%mat%A)
    obj%mat%A(ii) = REAL(ii, DFP)
  END DO

  CALL h5%Initiate(filename=filename, mode="WRITE")
  CALL h5%OPEN()
  CALL obj%Export(hdf5=h5, group="/A")
  CALL h5%DEALLOCATE()

  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  isok = h5%PathExists("/A/ivar/tPhysicalVarNames") .AND. &
         h5%PathExists("/A/jvar/tPhysicalVarNames")
  CALL OK(isok, "rectangle: Export writes ivar and jvar")
  CALL obj2%Import(hdf5=h5, group="/A", rowFedof=u1fedof, &
                   rowGeoFedof=u1geofedof, colFedof=u2fedof, &
                   colGeoFedof=u2geofedof)
  CALL h5%DEALLOCATE()

  CALL OK(obj2%isRectangle, "rectangle: isRectangle")
  CALL OK(ALL(obj2%SHAPE() .EQ. [8, 6]), "rectangle: shape = [8, 6]")
  CALL OK(ALL(obj2%mat%csr%JA .EQ. obj%mat%csr%JA), "rectangle: sparsity")
  CALL OK(ALL(ABS(obj2%mat%A - obj%mat%A) .LT. tol), "rectangle: values")
  CALL OK(ASSOCIATED(obj2%rowFedofs(1)%ptr, u1fedof), &
          "rectangle: rowFedofs(1)")
  CALL OK(ASSOCIATED(obj2%colFedofs(1)%ptr, u2fedof), &
          "rectangle: colFedofs(1)")

  CALL obj2%DEALLOCATE()
  CALL obj%DEALLOCATE()
END BLOCK

CALL u1%DEALLOCATE()
CALL u2%DEALLOCATE()
CALL u1geofedof%DEALLOCATE()
CALL u2geofedof%DEALLOCATE()
CALL u1fedof%DEALLOCATE()
CALL u2fedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
