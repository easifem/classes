!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Export the mesh format to an HDF5 file
!
! The dataset `engine` holds `GMSH` and the format line of the mesh
! file. The test exports two files with the format lines `4.1 0 8` and
! `4.1 0 4`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5name = "Export_test_3.h5"

CALL e%SetQuietMode(math%yes)

! Test 1: data size 8
CALL CheckEngine("./meshdata/square_tri3.msh", "GMSH 4.1 0 8")

! Test 2: data size 4
CALL CheckEngine("./meshdata/square_tri3_datasize4.msh", "GMSH 4.1 0 4")

CONTAINS

SUBROUTINE CheckEngine(mshname, expected)
  CHARACTER(*), INTENT(IN) :: mshname
  !! mesh file to export
  CHARACTER(*), INTENT(IN) :: expected
  !! expected value of the dataset engine

  TYPE(MSHFile_) :: msh
  TYPE(HDF5File_) :: hdf5
  TYPE(String) :: engine
  INTEGER(I4B) :: unitNo

  CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
  CALL msh%OPEN()
  CALL msh%READ()

  CALL hdf5%Initiate(filename=h5name, mode="NEW")
  CALL hdf5%OPEN()
  CALL msh%Export(hdf5=hdf5, group="")
  CALL hdf5%DEALLOCATE()
  CALL msh%DEALLOCATE()

  CALL hdf5%Initiate(filename=h5name, mode="READ")
  CALL hdf5%OPEN()
  CALL hdf5%READ(dsetname="/engine", vals=engine)
  CALL hdf5%DEALLOCATE()

  CALL OK(TRIM(engine%chars()) .EQ. expected, "Export: engine "//expected)

  ! delete the file written by the test
  OPEN (NEWUNIT=unitNo, FILE=h5name, STATUS="OLD", ACCESS="STREAM", &
        FORM="UNFORMATTED", ACTION="READWRITE")
  CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE CheckEngine

END PROGRAM main
