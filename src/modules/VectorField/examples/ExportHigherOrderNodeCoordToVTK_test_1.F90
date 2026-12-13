!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Write a high order mesh to a VTK file
!
! u has order 2 on square_3x2.h5 (two Quadrangle4 elements, 15 DOFs)
! and two space components. SetHigherOrderNodeCoord sets u to the
! coordinates of its DOFs. ExportHigherOrderNodeCoordToVTK writes them
! as the points of a VTK unstructured grid, with one Lagrange cell for
! each element. vtk is not initiated, so it is initiated with filename.
!
! The tests check that the file exists and that its Piece has 15
! points and 2 cells.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "ExportHigherOrderNodeCoordToVTK_test_1.toml"
CHARACTER(*), PARAMETER :: vtkFileName = &
                           "ExportHigherOrderNodeCoordToVTK_test_1.vtu"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u
TYPE(VTKFile_) :: vtk

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL u%SetHigherOrderNodeCoord()

! Test 1: write the file, vtk is initiated with filename
BLOCK
  LOGICAL(LGT) :: isok

  CALL OK(.NOT. vtk%isInitiated, "vtk not initiated before")
  CALL u%ExportHigherOrderNodeCoordToVTK(vtk=vtk, filename=vtkFileName)
  CALL vtk%DEALLOCATE()

  INQUIRE (FILE=vtkFileName, EXIST=isok)
  CALL OK(isok, "file exists")
END BLOCK

! Test 2: the Piece has the DOFs as points and the elements as cells
BLOCK
  CHARACTER(:), ALLOCATABLE :: buf
  INTEGER(I4B) :: unitNo, fsize

  INQUIRE (FILE=vtkFileName, SIZE=fsize)
  ALLOCATE (CHARACTER(fsize) :: buf)
  OPEN (NEWUNIT=unitNo, FILE=vtkFileName, ACCESS="STREAM", &
        FORM="UNFORMATTED", STATUS="OLD", ACTION="READ")
  READ (unitNo) buf
  CLOSE (unitNo)

  CALL OK(GetAttr(buf, 'NumberOfPoints="') .EQ. 15, "NumberOfPoints")
  CALL OK(GetAttr(buf, 'NumberOfCells="') .EQ. 2, "NumberOfCells")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Integer value of the attribute key="..." in buf, -1 if not found
FUNCTION GetAttr(buf, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: buf
  CHARACTER(*), INTENT(IN) :: key
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: i1, i2

  ans = -1
  i1 = INDEX(buf, key)
  IF (i1 .EQ. 0) RETURN
  i1 = i1 + LEN(key)
  i2 = INDEX(buf(i1:), '"')
  IF (i2 .LE. 1) RETURN
  READ (buf(i1:i1 + i2 - 2), *) ans
END FUNCTION GetAttr

END PROGRAM main
