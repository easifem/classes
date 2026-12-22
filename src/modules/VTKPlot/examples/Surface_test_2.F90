!> author: Shion Shimizu
! date: 2026-12-22
! summary: Surface with grid arrays calls f with z = 0
!
! Surface(x, y, f) with grid vectors x(:) and y(:) calls f with the
! point [x, y, 0]. Surface(x, y, f) with grid arrays x(:, :) and
! y(:, :) must do the same. The test builds the same 3 x 2 grid both
! ways and uses f(x) = x(1) + 10 x(3), which depends on the third
! entry. The two files must then be the same, line by line.

PROGRAM main
USE BaseType, ONLY: iface_SpaceFunction
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./Surface_test_2_vectors.vts"
CHARACTER(*), PARAMETER :: file2 = "./Surface_test_2_arrays.vts"
REAL(DFP), PARAMETER :: xgv(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: ygv(2) = [0.0_DFP, 1.0_DFP]
TYPE(VTKPlot_) :: obj
PROCEDURE(iface_SpaceFunction), POINTER :: f => NULL()
TYPE(String), ALLOCATABLE :: lines1(:), lines2(:)

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()
f => MyFunc

! Grid vectors: f gets [x, y, 0]
CALL obj%Surface(x=xgv, y=ygv, f=f, filename=file1)
CALL ReadAndDelete(file1, lines1)

! Grid arrays of the same grid
BLOCK
  REAL(DFP) :: x(3, 2), y(3, 2)
  INTEGER(I4B) :: ii, jj
  DO jj = 1, 2
    DO ii = 1, 3
      x(ii, jj) = xgv(ii)
      y(ii, jj) = ygv(jj)
    END DO
  END DO
  CALL obj%Surface(x=x, y=y, f=f, filename=file2)
  CALL ReadAndDelete(file2, lines2)
END BLOCK

! Test 1: the two files are the same
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = SIZE(lines1) .EQ. SIZE(lines2) .AND. SIZE(lines1) .GT. 0
  IF (isok) THEN
    DO ii = 1, SIZE(lines1)
      isok = isok .AND. (lines1(ii)%chars() .EQ. lines2(ii)%chars())
    END DO
  END IF
  CALL OK(isok, "grid arrays give the same surface as grid vectors")
END BLOCK

f => NULL()
CALL obj%DEALLOCATE()

CONTAINS

! The height; it depends on the third entry of the point.
PURE FUNCTION MyFunc(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! coordinates of the point
  REAL(DFP) :: ans
  !! height
  ans = x(1) + 10.0_DFP * x(3)
END FUNCTION MyFunc

! Read the lines of a file, then delete the file.
SUBROUTINE ReadAndDelete(fname, lines)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  TYPE(String), ALLOCATABLE, INTENT(OUT) :: lines(:)
  !! lines of the file
  TYPE(TxtFile_) :: afile

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)
END SUBROUTINE ReadAndDelete

END PROGRAM main
