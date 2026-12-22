!> author: Shion Shimizu
! date: 2026-12-22
! summary: GetIndx returns the integer tag of the line
!
! GetIndx returns the tag of the line as INTEGER(I4B), so it can be
! passed to a Gmsh function that takes tags. Here the tags of three
! lines make the curve loop of a triangle.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshLine_Class, ONLY: GmshLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
TYPE(GmshLine_) :: l1, l2, l3
INTEGER(I4B) :: ierr, loopTag, surfaceTag

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("GetIndx_test")

! three points: (0,0,0), (1,0,0), (1,1,0)
ierr = gmsh%model%geo%AddPoint(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=1)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=2)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=3)

CALL l1%Initiate(pointId=[1, 2], indx=4)
CALL l2%Initiate(pointId=[2, 3], indx=0)
CALL l3%Initiate(pointId=[3, 1], indx=0)

CALL l1%CreateGmshModel(gmsh=gmsh)
CALL l2%CreateGmshModel(gmsh=gmsh)
CALL l3%CreateGmshModel(gmsh=gmsh)

! Test 1: the tags are integers
BLOCK
  CALL OK(l1%GetIndx() .EQ. 4, "l1: tag")
  CALL OK(l2%GetIndx() .EQ. 5, "l2: tag from Gmsh")
  CALL OK(l3%GetIndx() .EQ. 6, "l3: tag from Gmsh")
END BLOCK

! Test 2: the tags go to a Gmsh function that takes integer tags
loopTag = gmsh%model%geo%AddCurveLoop( &
          curveTags=[l1%GetIndx(), l2%GetIndx(), l3%GetIndx()])
surfaceTag = gmsh%model%geo%AddPlaneSurface(wireTags=[loopTag])
ierr = gmsh%model%geo%Synchronize()

BLOCK
  CALL OK(loopTag .GT. 0, "curve loop added")
  CALL OK(surfaceTag .GT. 0, "surface added")
END BLOCK

! Test 3: the boundary of the surface is the three lines
BLOCK
  INTEGER(I4B), ALLOCATABLE :: outDimTags(:, :)
  INTEGER(I4B) :: dimTags(2, 1)
  dimTags(:, 1) = [2, surfaceTag]
  ierr = gmsh%model%GetBoundary(dimTags=dimTags, outDimTags=outDimTags, &
                                combined=.FALSE., oriented=.FALSE.)
  CALL OK(ierr .EQ. 0, "GetBoundary: no error")
  CALL OK(SIZE(outDimTags, 2) .EQ. 3, "surface has three lines")
  CALL OK(ALL(outDimTags(2, :) .EQ. [l1%GetIndx(), l2%GetIndx(), &
                                     l3%GetIndx()]), "lines l1, l2, l3")
END BLOCK

ierr = gmsh%Finalize()
END PROGRAM main
