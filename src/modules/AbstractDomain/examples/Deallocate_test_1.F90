!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a domain and initiate it again
!
! Deallocate resets the meta data and frees the node coordinates and
! the kdtree. The domain can then be initiated again.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes and four Quadrangle4 elements (13 to 16).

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

! Test 1: Deallocate resets the domain
BLOCK
  CALL obj%InitiateKdtree()
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetNSD() .EQ. 0_I4B, "nsd")
  CALL OK(obj%GetTotalNodes() .EQ. 0_I4B, "tNodes")
END BLOCK

! Test 2: the domain can be initiated again
BLOCK
  CALL obj%Initiate(hdf5=meshfile, group="")
  CALL OK(obj%GetTotalNodes() .EQ. 9_I4B, "Initiate again")
END BLOCK

! Test 3: DeallocateKdtree keeps the domain
BLOCK
  CALL obj%InitiateKdtree()
  CALL obj%DeallocateKdtree()
  CALL OK(obj%IsInitiated(), "DeallocateKdtree")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
