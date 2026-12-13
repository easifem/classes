!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate and DEALLOCATE a native linear solver
!
! ImportFromToml reads the options of the [gmres] table of
! LinSolver_test.toml and calls Initiate. Initiate can also be called
! directly; then the default options are used. DEALLOCATE empties the
! solver, which can be initiated again.

PROGRAM main
USE BaseType, ONLY: TypeSolverNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinSolver_Class, ONLY: LinSolver_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "LinSolver_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-20_DFP
TYPE(LinSolver_) :: solver
INTEGER(I4B) :: solverName, maxIter, krylovSubspaceSize
REAL(DFP) :: rtol, atol

CALL e%SetQuietMode(math%yes)

! Test 1: ImportFromToml initiates the solver with the toml options
CALL solver%ImportFromToml(filename=tomlFileName, tomlName="gmres")
CALL OK(solver%IsInitiated(), "ImportFromToml: initiated")
CALL solver%GetParam(solverName=solverName, maxIter=maxIter, &
                     krylovSubspaceSize=krylovSubspaceSize, rtol=rtol, &
                     atol=atol)
CALL OK(solverName .EQ. TypeSolverNameOpt%gmres, "solverName = GMRES")
CALL OK(maxIter .EQ. 200, "maxIter = 200")
CALL OK(krylovSubspaceSize .EQ. 10, "krylovSubspaceSize = 10")
CALL OK(ABS(rtol - 1.0E-12_DFP) .LT. tol .AND. &
        ABS(atol - 1.0E-14_DFP) .LT. tol, "rtol, atol")

! Test 2: DEALLOCATE empties the solver
CALL solver%DEALLOCATE()
CALL OK(.NOT. solver%IsInitiated(), "DEALLOCATE: not initiated")
CALL OK(.NOT. ASSOCIATED(solver%GetMatrixPointer()), &
        "DEALLOCATE: no matrix")

! Test 3: Initiate with the default options
CALL solver%Initiate()
CALL OK(solver%IsInitiated(), "Initiate: initiated")
CALL solver%DEALLOCATE()

! Test 4: the solver can be imported again after DEALLOCATE
CALL solver%ImportFromToml(filename=tomlFileName, tomlName="cg")
CALL solver%GetParam(solverName=solverName)
CALL OK(solver%IsInitiated() .AND. solverName .EQ. TypeSolverNameOpt%cg, &
        "ImportFromToml again: CG")

CALL solver%DEALLOCATE()
END PROGRAM main
