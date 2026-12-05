!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Deallocate a matrix field
!
! A matrix field is initiated from the scalar field u. The Dirichlet
! boundary condition is applied with dbcPtrs = [1, 2], so the Dirichlet
! submatrix is initiated as well.
!
! DEALLOCATE frees the matrix, the submatrix and the Dirichlet data.
! The field can then be initiated again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: obj

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)
CALL obj%Set(VALUE=1.0_DFP)
CALL obj%ApplyDirichletBC(dbcPtrs=[1, 2])

! Test 1: DEALLOCATE resets the matrix field
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "DEALLOCATE: IsInitiated is false")
  CALL OK(.NOT. obj%IsSubmatInitiated(), &
          "DEALLOCATE: IsSubmatInitiated is false")
  CALL OK(.NOT. ALLOCATED(obj%mat%A), "DEALLOCATE: mat%A")
  CALL OK(.NOT. ALLOCATED(obj%dbcPtrs), "DEALLOCATE: dbcPtrs")
  CALL OK(obj%tdbcPtrs .EQ. 0, "DEALLOCATE: tdbcPtrs = 0")
  CALL OK(.NOT. obj%isRectangle, "DEALLOCATE: isRectangle is false")
END BLOCK

! Test 2: a deallocated matrix field can be initiated again
BLOCK
  CALL obj%Initiate(obj2=u)
  CALL OK(obj%IsInitiated(), "Initiate again: IsInitiated")
  CALL OK(ALL(obj%SHAPE() .EQ. [6, 6]), "Initiate again: shape")
END BLOCK

CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
