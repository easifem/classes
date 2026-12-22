!> author: Shion Shimizu
! date: 2026-12-22
! summary: Plot with wrong input writes no file in a debug build
!
! Plot(x, y, z, filename) and Plot(x, y, z, f, filename) with grid
! arrays x(:, :, :), y(:, :, :) and z(:, :, :) write a VTK structured
! grid file. In a debug build they check the input first: if z has
! another shape than x, or if f is not associated, they raise an error
! and return without writing the file. A release build does not check,
! so the tests with wrong input run only in a debug build.

PROGRAM main
USE BaseType, ONLY: iface_SpaceFunction
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "./Plot_test_4.vts"
TYPE(VTKPlot_) :: obj
REAL(DFP) :: x(2, 2, 1), y(2, 2, 1), z(2, 2, 1)
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()

! the unit square in the plane z = 0
x(:, :, 1) = RESHAPE([0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])
y(:, :, 1) = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP], [2, 2])
z = 0.0_DFP

! Test 1: right input writes the file
BLOCK
  CALL obj%Plot(x=x, y=y, z=z, filename=outFile)
  INQUIRE (FILE=outFile, EXIST=isok)
  CALL OK(isok, "right input: file written")
  IF (isok) CALL DeleteFile(outFile)
END BLOCK

#ifdef DEBUG_VER
CALL e%SetStopOnError(math%no)

! Test 2: z has another shape; one error and no file
BLOCK
  REAL(DFP) :: z2(3, 2, 1)
  INTEGER(I4B) :: nerr

  z2 = 0.0_DFP
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Plot(x=x, y=y, z=z2, filename=outFile)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "z of another shape: one error")
  INQUIRE (FILE=outFile, EXIST=isok)
  CALL OK(.NOT. isok, "z of another shape: no file")
  IF (isok) CALL DeleteFile(outFile)
END BLOCK

! Test 3: f is not associated; one error and no file
BLOCK
  PROCEDURE(iface_SpaceFunction), POINTER :: f
  INTEGER(I4B) :: nerr

  f => NULL()
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Plot(x=x, y=y, z=z, f=f, filename=outFile)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "f not associated: one error")
  INQUIRE (FILE=outFile, EXIST=isok)
  CALL OK(.NOT. isok, "f not associated: no file")
  IF (isok) CALL DeleteFile(outFile)
END BLOCK

CALL e%SetStopOnError(math%yes)
#endif

CALL obj%DEALLOCATE()

CONTAINS

! Delete a file.
SUBROUTINE DeleteFile(fname)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  TYPE(TxtFile_) :: afile

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%DEALLOCATE(Delete=math%yes)
END SUBROUTINE DeleteFile

END PROGRAM main
