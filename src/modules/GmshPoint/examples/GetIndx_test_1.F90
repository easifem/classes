!> author: Shion Shimizu
! date: 2026-12-22
! summary: GetIndx returns the integer tag of the point
!
! GetIndx returns the tag of the point as INTEGER(I4B), so it can be
! passed to a Gmsh function that takes a tag. Here the tags of two
! points are the end points of a line.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshPoint_Class, ONLY: GmshPoint_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
TYPE(GmshPoint_) :: p1, p2
INTEGER(I4B) :: ierr, lineTag

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("GetIndx_test")

CALL p1%Initiate(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                 meshSize=0.5_DFP, indx=3)
CALL p2%Initiate(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                 meshSize=0.5_DFP, indx=0)

CALL p1%CreateGmshModel(gmsh=gmsh)
CALL p2%CreateGmshModel(gmsh=gmsh)

! Test 1: the tags are integers
BLOCK
  CALL OK(p1%GetIndx() .EQ. 3, "p1: tag")
  CALL OK(p2%GetIndx() .EQ. 4, "p2: tag from Gmsh")
END BLOCK

! Test 2: the tags go to a Gmsh function that takes integer tags
lineTag = gmsh%model%geo%AddLine(startTag=p1%GetIndx(), &
                                 endTag=p2%GetIndx())
ierr = gmsh%model%geo%Synchronize()

BLOCK
  CALL OK(lineTag .GT. 0, "line added")
END BLOCK

! Test 3: the end points of the line are p1 and p2
BLOCK
  INTEGER(I4B), ALLOCATABLE :: outDimTags(:, :)
  INTEGER(I4B) :: dimTags(2, 1)
  dimTags(:, 1) = [1, lineTag]
  ierr = gmsh%model%GetBoundary(dimTags=dimTags, outDimTags=outDimTags, &
                                combined=.FALSE., oriented=.FALSE.)
  CALL OK(ierr .EQ. 0, "GetBoundary: no error")
  CALL OK(SIZE(outDimTags, 2) .EQ. 2, "line has two end points")
  CALL OK(outDimTags(2, 1) .EQ. p1%GetIndx(), "start point is p1")
  CALL OK(outDimTags(2, 2) .EQ. p2%GetIndx(), "end point is p2")
END BLOCK

ierr = gmsh%Finalize()
END PROGRAM main
