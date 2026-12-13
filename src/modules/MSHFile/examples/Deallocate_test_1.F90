!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a mesh file object and use it again
!
! Deallocate closes the file and clears the mesh data. The same object
! can then be initiated again and read again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/square_tri3.msh"
TYPE(MSHFile_) :: msh

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

! Test 1: after Deallocate the file is closed and not initiated
BLOCK
  CALL msh%DEALLOCATE()
  CALL OK(.NOT. msh%IsOpen(), "Deallocate: file is closed")
  CALL OK(.NOT. msh%IsInitiated(), "Deallocate: not initiated")
END BLOCK

! Test 2: the object can be initiated and read again
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  INTEGER(I4B) :: ierr
  CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
  CALL msh%OPEN()
  ierr = -1
  CALL msh%READ(error=ierr)
  CALL OK(ierr .EQ. 0, "Deallocate: read again")
  nptrs = msh%GetIntNodeNumber(dim=2, tag=1)
  CALL OK(SIZE(nptrs) .EQ. 1, "Deallocate: surface 1 after read again")
END BLOCK

CALL msh%DEALLOCATE()
END PROGRAM main
