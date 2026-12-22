!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate and deallocate the LIS linear solver
!
! ImportFromToml reads the options of the solver from a TOML table and
! then calls Initiate, which creates the LIS solver object. DEALLOCATE
! destroys it. A second ImportFromToml on an initiated solver first
! deallocates it.
!
! The LIS library is started by LisOmpEngine_%Initiate before the
! solver is initiated, and stopped after it is deallocated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinSolverLis_Class, ONLY: LinSolverLis_
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "LinSolverLis_test.toml"
TYPE(LisOmpEngine_) :: lis
TYPE(LinSolverLis_) :: solver

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()

! Test 1: a new solver is not initiated
BLOCK
  CALL OK(.NOT. solver%IsInitiated(), "new solver: not initiated")
END BLOCK

! Test 2: ImportFromToml initiates the solver
BLOCK
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName="cg")
  CALL OK(solver%IsInitiated(), "ImportFromToml: initiated")
  CALL OK(.NOT. ASSOCIATED(solver%GetMatrixPointer()), &
          "ImportFromToml: no matrix yet")
END BLOCK

! Test 3: import again, with other options
BLOCK
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName="gmres")
  CALL OK(solver%IsInitiated(), "second ImportFromToml: initiated")
END BLOCK

! Test 4: a direct second Initiate replaces the LIS solver
BLOCK
  CALL solver%Initiate()
  CALL OK(solver%IsInitiated(), "second Initiate: initiated")
END BLOCK

! Test 5: DEALLOCATE
BLOCK
  CALL solver%DEALLOCATE()
  CALL OK(.NOT. solver%IsInitiated(), "DEALLOCATE: not initiated")
END BLOCK

! Test 6: DEALLOCATE twice does nothing more
BLOCK
  CALL solver%DEALLOCATE()
  CALL OK(.NOT. solver%IsInitiated(), "DEALLOCATE twice: not initiated")
END BLOCK

CALL lis%DEALLOCATE()
END PROGRAM main
