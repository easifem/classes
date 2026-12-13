!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Give the matrix to the LIS linear solver
!
! Set(amat) stores a pointer to the LIS matrix field and sets the
! numbers of rows and columns of the solver options from the shape of
! the matrix. The matrix is the 6 x 6 matrix of a scalar field on the
! six nodes of square_3x2.h5.
!
! The LIS library is started by LisOmpEngine_%Initiate before any LIS
! object is made, and stopped after all of them are deallocated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE LinSolverLis_Class, ONLY: LinSolverLis_
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "LinSolverLis_test.toml"
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: x
TYPE(MatrixFieldLis_), TARGET :: amat
TYPE(LinSolverLis_) :: solver
INTEGER(I4B) :: nrow, ncol, gnrow, gncol

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL amat%Initiate(obj2=x)
CALL solver%ImportFromToml(filename=tomlFileName, tomlName="cg")

! Test 1: the solver points to the matrix
BLOCK
  CALL solver%Set(amat=amat)
  CALL OK(ASSOCIATED(solver%GetMatrixPointer(), amat), &
          "Set: matrix pointer")
END BLOCK

! Test 2: the sizes come from the shape of the matrix
BLOCK
  CALL solver%GetParam(localNumRow=nrow, localNumColumn=ncol, &
                       globalNumRow=gnrow, globalNumColumn=gncol)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6, "Set: local sizes")
  CALL OK(gnrow .EQ. 6 .AND. gncol .EQ. 6, "Set: global sizes")
END BLOCK

CALL solver%DEALLOCATE()
CALL amat%DEALLOCATE()
CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main
