!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Make a file name for one physical group
!
! OutputFileName joins the path and the name of the mesh file, the
! kind of the group (see WhoAmI) and the group name with "_", and adds
! the extension of the mesh file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                      status="OLD", action="READ")
CALL mshFile%OPEN()
CALL obj%READ(mshFile=mshFile, error=error)

! Test 1: file names of a surface and a curve group
BLOCK
  TYPE(String) :: ans

  ans = obj%OutputFileName(mshFile=mshFile, indx=4)
  CALL OK(ans%chars() .EQ. &
          "./meshdata/physical_names_PhysicalSurface_domain.msh", &
          "OutputFileName: surface group")

  ans = obj%OutputFileName(mshFile=mshFile, indx=2)
  CALL OK(ans%chars() .EQ. &
          "./meshdata/physical_names_PhysicalCurve_bottom.msh", &
          "OutputFileName: curve group")
END BLOCK

CALL mshFile%DEALLOCATE()
CALL obj%DEALLOCATE()

END PROGRAM main
