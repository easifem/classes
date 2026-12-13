!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the showTime option
!
! With showTime true, a debug build prints the time of some domain
! operations, for example InitiateKdtree. The domain is not changed.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: switch showTime on and off
BLOCK
  CALL obj%SetShowTime(math%yes)
  CALL obj%InitiateKdtree()
  CALL obj%SetShowTime(math%no)
  CALL OK(obj%IsInitiated(), "domain is not changed")
  CALL OK(obj%GetTotalNodes() .EQ. 9_I4B, "number of nodes")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
