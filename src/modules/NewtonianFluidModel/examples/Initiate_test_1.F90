!> author: Shion Shimizu
! date: 2026-12-21
! summary: Initiate a Newtonian fluid model
!
! Initiate sets the name (default "NewtonianFluidModel") and the dynamic
! viscosity, and marks the model as initiated. It deallocates the model
! first, so a second call replaces the data.
!
! The tests check:
!
! - name, dynamic viscosity and the init flag after Initiate,
! - a second Initiate replaces the data; the default name,
! - Export works after Initiate, without SetIsInitiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Initiate_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(NewtonianFluidModel_) :: obj
TYPE(HDF5File_) :: hdf5
REAL(DFP) :: mu
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)

! Test 1: name, dynamic viscosity and the init flag
CALL obj%Initiate(name="water", dynamicViscosity=1.0E-3_DFP)
CALL OK(obj%GetName() .EQ. "water", "Initiate: name")
CALL OK(ABS(obj%GetDynamicViscosity() - 1.0E-3_DFP) .LT. tol, &
        "Initiate: dynamicViscosity")
CALL OK(obj%IsInitiated(), "Initiate: initiated")

! Test 2: a second Initiate replaces the data; the default name
CALL obj%Initiate(dynamicViscosity=2.0E-3_DFP)
CALL OK(obj%GetName() .EQ. "NewtonianFluidModel", "Initiate: default name")
CALL OK(ABS(obj%GetDynamicViscosity() - 2.0E-3_DFP) .LT. tol, &
        "Initiate again: dynamicViscosity")
CALL OK(obj%IsInitiated(), "Initiate again: initiated")

! Test 3: Export works without SetIsInitiated
CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/fluid")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()
CALL hdf5%READ(dsetname="/fluid/dynamicViscosity", vals=mu)
CALL OK(ABS(mu - 2.0E-3_DFP) .LT. tol, "Export: dynamicViscosity")
CALL hdf5%DEALLOCATE(delete=.TRUE.)

CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "no error")

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
END PROGRAM main
