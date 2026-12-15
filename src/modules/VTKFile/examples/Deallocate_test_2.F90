!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Deallocate closes the scratch file of the appended data
!
! A VTKFile with appended data opens two units: the VTK file and a scratch
! file. Deallocate closes both, with and without delete=.TRUE. The test
! counts the open units before and after.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_APPENDED
USE VTKFile_Class, ONLY: VTK_BINARY_APPENDED
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Deallocate_test_2.vtu"
TYPE(VTKFile_) :: obj
INTEGER(I4B) :: n0

CALL e%SetQuietMode(math%yes)

n0 = CountOpenUnits()

! Test 1: delete=.TRUE. on an open file with base64 appended data
BLOCK
  LOGICAL(LGT) :: exists

  CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                           dataFormat=VTK_BINARY_APPENDED, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL OK(CountOpenUnits() .EQ. n0 + 2, &
          "InitiateVTKFile: opens the file and the scratch file")

  CALL obj%DEALLOCATE(delete=math%yes)
  CALL OK(CountOpenUnits() .EQ. n0, &
          "Deallocate(delete=.TRUE.), base64: all units closed")

  INQUIRE (FILE=filename, EXIST=exists)
  CALL OK(.NOT. exists, "Deallocate(delete=.TRUE.): file deleted")
END BLOCK

! Test 2: delete=.TRUE. on an open file with raw appended data
BLOCK
  CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                           dataFormat=VTK_APPENDED, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%DEALLOCATE(delete=math%yes)
  CALL OK(CountOpenUnits() .EQ. n0, &
          "Deallocate(delete=.TRUE.), raw: all units closed")
END BLOCK

! Test 3: without delete, the appended data is written before the
! scratch file is closed
BLOCK
  INTEGER(I4B) :: fileSize0, fileSize1

  CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                           dataFormat=VTK_BINARY_APPENDED, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%WriteDataArray(name=String("x"), x=[1.0_DFP, 2.0_DFP])
  CALL obj%DEALLOCATE()
  CALL OK(CountOpenUnits() .EQ. n0, "Deallocate: all units closed")
  INQUIRE (FILE=filename, SIZE=fileSize0)

  ! 100 values more need 800 bytes more, or 1066 characters in base64
  CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                           dataFormat=VTK_BINARY_APPENDED, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%WriteDataArray(name=String("x"), x=SPREAD(1.0_DFP, 1, 102))
  CALL obj%DEALLOCATE()
  INQUIRE (FILE=filename, SIZE=fileSize1)
  CALL OK(fileSize1 - fileSize0 .GE. 1000, &
          "Deallocate: appended data is written")
END BLOCK

! Test 4: Deallocate after Close, and a second Deallocate
BLOCK
  CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                           dataFormat=VTK_BINARY_APPENDED, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%CLOSE()
  CALL obj%DEALLOCATE(delete=math%yes)
  CALL obj%DEALLOCATE()
  CALL OK(CountOpenUnits() .EQ. n0, &
          "Deallocate after Close: all units closed")
END BLOCK

CONTAINS

! Count the open units that OPEN with NEWUNIT can give.
! These unit numbers are negative.
FUNCTION CountOpenUnits() RESULT(ans)
  INTEGER(I4B) :: ans
  !! number of open units
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isOpened

  ans = 0
  DO ii = -200, -10
    INQUIRE (UNIT=ii, OPENED=isOpened)
    IF (isOpened) ans = ans + 1
  END DO
END FUNCTION CountOpenUnits

END PROGRAM main
