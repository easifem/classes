!> author: Shion Shimizu
! date: 2026-12-21
! summary: Read a Newtonian fluid model from a toml table
!
! ImportFromToml reads the table tomlName of the file. The table has
! the keys name (optional, default "NewtonianFluidModel") and
! dynamicViscosity (required). The model is initiated afterwards.
!
! A table without dynamicViscosity is a user error. A debug build
! raises one error. A release build does not check it, so the test
! runs that case only in a debug build.
!
! The tests check:
!
! - name, dynamic viscosity and the init flag after the import,
! - the default name when the table has no name,
! - an initiated model can be imported again, without an error,
! - (debug) a table without dynamicViscosity gives one error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./NewtonianFluidModel_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(NewtonianFluidModel_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)

! Test 1: name, dynamic viscosity and the init flag
CALL obj%ImportFromToml(tomlName="fluid", filename=filename)
CALL OK(obj%GetName() .EQ. "water", "fluid: name")
CALL OK(ABS(obj%GetDynamicViscosity() - 1.0E-3_DFP) .LT. tol, &
        "fluid: dynamicViscosity")
CALL OK(obj%IsInitiated(), "fluid: initiated")

! Test 2: the default name; obj is initiated before this import
CALL obj%ImportFromToml(tomlName="noName", filename=filename)
CALL OK(obj%GetName() .EQ. "NewtonianFluidModel", "noName: default name")
CALL OK(ABS(obj%GetDynamicViscosity() - 2.0E-3_DFP) .LT. tol, &
        "noName: dynamicViscosity")
CALL OK(obj%IsInitiated(), "noName: initiated")
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "no error")

#ifdef DEBUG_VER
! Test 3: no dynamicViscosity is a user error
CALL obj%ImportFromToml(tomlName="noViscosity", filename=filename)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "noViscosity: one error")
#endif

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
END PROGRAM main
