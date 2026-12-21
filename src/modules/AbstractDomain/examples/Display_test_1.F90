!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content and the meta data of a domain
!
! Display prints the message, the meta data, the number of elements and
! entities, and the meshes. DisplayDomainInfo prints the message and the
! meta data. An empty domain prints only the message and that it is not
! initiated.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes and four Quadrangle4 elements.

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

! Test 3: the message is the first line of the output
BLOCK
  INTEGER(I4B) :: unitno
  CHARACTER(80) :: line

  OPEN (NEWUNIT=unitno, STATUS="scratch", ACTION="readwrite")
  CALL obj%Display("my domain:", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)") line
  CALL OK(INDEX(line, "my domain:") .GT. 0, "Display: message")
  CLOSE (unitno)

  OPEN (NEWUNIT=unitno, STATUS="scratch", ACTION="readwrite")
  CALL obj%DisplayDomainInfo("my info:", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)") line
  CALL OK(INDEX(line, "my info:") .GT. 0, "DisplayDomainInfo: message")
  CLOSE (unitno)
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
