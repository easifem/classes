!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set gives the matrix to a native linear solver
!
! u is a scalar field with 6 DOFs on square_3x2.h5, so the matrix
! amat is 6 x 6. Set stores a pointer to amat, sets the number of rows
! and columns from its shape and allocates the workspace of the solver.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE LinSolver_Class, ONLY: LinSolver_
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "LinSolver_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_), TARGET :: amat
TYPE(LinSolver_) :: solver
INTEGER(I4B) :: nrow, ncol, lrow, lcol

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL amat%Initiate(obj2=u)
CALL solver%ImportFromToml(filename=tomlFileName, tomlName="gmres")

! Test 1: no matrix before Set
CALL OK(.NOT. ASSOCIATED(solver%GetMatrixPointer()), "before Set: no amat")

! Test 2: Set stores a pointer to amat
CALL solver%Set(amat=amat)
CALL OK(ASSOCIATED(solver%GetMatrixPointer(), amat), "Set: amat")

! Test 3: Set takes the sizes from the shape of amat
CALL solver%GetParam(globalNumRow=nrow, globalNumColumn=ncol, &
                     localNumRow=lrow, localNumColumn=lcol)
CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6, "Set: global size 6 x 6")
CALL OK(lrow .EQ. 6 .AND. lcol .EQ. 6, "Set: local size 6 x 6")

CALL solver%DEALLOCATE()
CALL amat%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
