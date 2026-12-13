!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Set the properties of a CSV file and get the chunk size
!
! SetCSVFileProperties sets every property it is given. A property
! that is not given is reset to its default value. GetChunkSize
! returns the chunk size, whose default is MAX_CHUNK_SIZE.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: MAX_CHUNK_SIZE
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CSVFile_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: default chunk size
  BLOCK
    CALL OK(obj%GetChunkSize() .EQ. MAX_CHUNK_SIZE, &
            "GetChunkSize: default")
  END BLOCK

  ! Test 2: set the chunk size
  BLOCK
    CALL obj%SetCSVFileProperties(chunk_size=16, isQuotedStrings=.FALSE.)
    CALL OK(obj%GetChunkSize() .EQ. 16, "SetCSVFileProperties: set")
  END BLOCK

  ! Test 3: a chunk size that is not given goes back to the default
  BLOCK
    CALL obj%SetCSVFileProperties(isQuotedData=.TRUE.)
    CALL OK(obj%GetChunkSize() .EQ. MAX_CHUNK_SIZE, &
            "SetCSVFileProperties: reset")
  END BLOCK

  ! Test 4: Deallocate resets the chunk size
  BLOCK
    CALL obj%SetCSVFileProperties(chunk_size=8)
    CALL obj%DEALLOCATE()
    CALL OK(obj%GetChunkSize() .EQ. MAX_CHUNK_SIZE, &
            "Deallocate: chunk size")
  END BLOCK
END PROGRAM main
