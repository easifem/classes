!> author: Shion Shimizu
! date: 2026-12-22
! summary: Scatter3D writes one vertex cell per point
!
! A PolyData piece needs cells to show its points in ParaView. Every
! Scatter3D overload writes a Verts element with one vertex cell per
! point: NumberOfVerts is the number of points, connectivity is
! 0, 1, ..., n - 1 and offsets is 1, 2, ..., n. Scatter3D(x, y, z) and
! Scatter3D(x, y) write ASCII, so the test also reads these values;
! the other two overloads write binary data.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "./Scatter3D_test_3.vtp"
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 0.5_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: z(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
TYPE(VTKPlot_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()

! Test 1: Scatter3D(x, y, z, label, filename), ASCII
CALL obj%Scatter3D(x=x, y=y, z=z, label="height", filename=outFile)
CALL CheckVerts("Scatter3D(x, y, z)", isAscii=.TRUE.)

! Test 2: Scatter3D(x, y, label, filename), ASCII
CALL obj%Scatter3D(x=x, y=y, label="height", filename=outFile)
CALL CheckVerts("Scatter3D(x, y)", isAscii=.TRUE.)

! Test 3: Scatter3D(x, y, z(:, :), label, filename), binary
BLOCK
  REAL(DFP) :: zz(3, 2)
  zz(:, 1) = z
  zz(:, 2) = 2.0_DFP * z
  CALL obj%Scatter3D(x=x, y=y, z=zz, label="u", filename=outFile)
  CALL CheckVerts("Scatter3D(x, y, z(:,:))", isAscii=.FALSE.)
END BLOCK

! Test 4: Scatter3D(x, y, z, w(:, :), label, filename), binary
BLOCK
  REAL(DFP) :: w(3, 2)
  w(:, 1) = z
  w(:, 2) = 2.0_DFP * z
  CALL obj%Scatter3D(x=x, y=y, z=z, w=w, label="w", filename=outFile)
  CALL CheckVerts("Scatter3D(x, y, z, w(:,:))", isAscii=.FALSE.)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Read outFile, delete it, and check its Verts element.
SUBROUTINE CheckVerts(label, isAscii)
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks
  LOGICAL, INTENT(IN) :: isAscii
  !! if true, also check the values of connectivity and offsets
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  CHARACTER(:), ALLOCATABLE :: buf
  INTEGER(I4B) :: nPiece, n0, n1, n2, n3, ival(3)
  LOGICAL :: isok

  CALL afile%Initiate(filename=outFile, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  nPiece = FindLine(lines, '<Piece ')
  isok = nPiece .GT. 0
  IF (isok) isok = INDEX(lines(nPiece)%chars(), 'NumberOfVerts="3"') .GT. 0
  CALL OK(isok, label//": NumberOfVerts is 3")

  n0 = FindLine(lines, '<Verts>')
  n1 = FindLine(lines, 'Name="connectivity"')
  n2 = FindLine(lines, 'Name="offsets"')
  n3 = FindLine(lines, '</Verts>')
  isok = n0 .GT. 0 .AND. n1 .GT. n0 .AND. n2 .GT. n1 .AND. n3 .GT. n2
  CALL OK(isok, label//": Verts element")

  IF (isok .AND. isAscii) THEN
    buf = lines(n1 + 1)%chars()
    READ (buf, *) ival
    CALL OK(ALL(ival .EQ. [0, 1, 2]), label//": connectivity")
    buf = lines(n2 + 1)%chars()
    READ (buf, *) ival
    CALL OK(ALL(ival .EQ. [1, 2, 3]), label//": offsets")
  END IF
END SUBROUTINE CheckVerts

! Return the number of the first line that contains key; 0 if none.
FUNCTION FindLine(lines, key) RESULT(ans)
  TYPE(String), INTENT(IN) :: lines(:)
  !! lines of the file
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! line number
  INTEGER(I4B) :: ii

  ans = 0
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), key) .GT. 0) THEN
      ans = ii
      RETURN
    END IF
  END DO
END FUNCTION FindLine

END PROGRAM main
