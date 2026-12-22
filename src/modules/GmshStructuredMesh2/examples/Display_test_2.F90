!> author: Shion Shimizu
! date: 2026-12-22
! summary: Display of an empty, an initiated and a deallocated grid
!
! Display works before Initiate and after Deallocate: it says that the
! arrays are not allocated and still prints the counters. After
! Initiate it prints the arrays, and the mesh type name of each edge.
! The grid has one segment on each axis; axis 1 uses Bump and axis 2
! Progression. The test writes to a text file and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE GmshStructuredMesh2_Class, ONLY: TypeGmshStructuredMesh2Opt
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Display_test_2_out.txt"
TYPE(GmshStructuredMesh2_) :: obj
CHARACTER(:), ALLOCATABLE :: txt

CALL e%SetQuietMode(math%yes)

! Test 1: an empty object
BLOCK
  txt = DisplayText("empty grid")
  CALL OK(INDEX(txt, "empty grid") .GT. 0, "empty: msg")
  CALL OK(INDEX(txt, "allPoints allocated: FALSE") .GT. 0, &
          "empty: allPoints not allocated")
  CALL OK(INDEX(txt, "edge_meshType allocated: FALSE") .GT. 0, &
          "empty: edge_meshType not allocated")
  CALL OK(INDEX(txt, "Total surfaces") .GT. 0, "empty: counters")
END BLOCK

! Test 2: an initiated object shows the mesh type name of each edge
BLOCK
  REAL(DFP) :: p1(3, 2), p2(3, 2)
  p1 = 0.0_DFP
  p1(1, 2) = 1.0_DFP
  p2 = 0.0_DFP
  p2(2, 2) = 1.0_DFP
  CALL obj%Initiate( &
    filename="Display_test_2.msh", &
    pointsOnAxis1=p1, transfinitePointsOnAxis1=[3], &
    pointsOnAxis2=p2, transfinitePointsOnAxis2=[3], &
    meshTypeOnAxis1=[TypeGmshStructuredMesh2Opt%bump], &
    meshTypeOnAxis2=[TypeGmshStructuredMesh2Opt%progression])
  txt = DisplayText("initiated grid")
  CALL OK(INDEX(txt, "allPoints allocated: TRUE") .GT. 0, &
          "initiated: allPoints allocated")
  CALL OK(INDEX(txt, "edge_meshType allocated: TRUE") .GT. 0, &
          "initiated: edge_meshType allocated")
  CALL OK(INDEX(txt, "(1) Bump") .GT. 0, "initiated: edge 1 is Bump")
  CALL OK(INDEX(txt, "(3) Progression") .GT. 0, &
          "initiated: edge 3 is Progression")
END BLOCK

! Test 3: a deallocated object
BLOCK
  CALL obj%DEALLOCATE()
  txt = DisplayText("deallocated grid")
  CALL OK(INDEX(txt, "allPoints allocated: FALSE") .GT. 0, &
          "deallocated: allPoints not allocated")
  CALL OK(INDEX(txt, "Total surfaces") .GT. 0, "deallocated: counters")
END BLOCK

CONTAINS

FUNCTION DisplayText(msg) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: msg
  CHARACTER(:), ALLOCATABLE :: ans
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display(msg, unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  ans = ""
  DO ii = 1, SIZE(lines)
    ans = ans//" "//TRIM(ADJUSTL(lines(ii)%chars()))
  END DO
END FUNCTION DisplayText

END PROGRAM main
