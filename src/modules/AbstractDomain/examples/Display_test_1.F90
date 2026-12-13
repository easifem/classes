!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content and the meta data of a domain
!
! Display prints the meta data, the number of elements and entities,
! and the state of the node coordinates and of the kdtree.
! DisplayDomainInfo prints the meta data only. An empty domain prints
! only that it is not initiated.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes and four Quadrangle4 elements.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! Test 1: display an empty domain
BLOCK
  CALL obj%Display("empty domain:")
  CALL obj%DisplayDomainInfo("empty domain info:")
  CALL OK(.NOT. obj%IsInitiated(), "empty domain")
END BLOCK

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 2: display an initiated domain
BLOCK
  CALL obj%Display("domain:")
  CALL obj%DisplayDomainInfo("domain info:")
  CALL OK(obj%IsInitiated(), "domain is not changed")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
