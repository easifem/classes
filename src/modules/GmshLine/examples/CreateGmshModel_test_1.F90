!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add Gmsh lines to a Gmsh model
!
! CreateGmshModel adds the line to the built-in (geo) kernel of Gmsh.
! The end points must already be in the model. A line with indx > 0
! keeps its tag. A line with indx = 0 gets the tag that Gmsh chooses,
! and CreateGmshModel stores it in indx.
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
TYPE(GmshLine_) :: l1, l2
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("GmshLine_test")

! three points: (0,0,0), (1,0,0), (1,1,0)
ierr = gmsh%model%geo%AddPoint(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=1)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=2)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=3)

CALL l1%Initiate(pointId=[1, 2], indx=2)
CALL l2%Initiate(pointId=[2, 3], indx=0)

CALL l1%CreateGmshModel(gmsh=gmsh)
CALL l2%CreateGmshModel(gmsh=gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 1: a line with a tag keeps it
BLOCK
  CALL OK(l1%GetIndx() .EQ. 2, "l1: tag kept")
END BLOCK

! Test 2: a line without a tag gets the next free tag
BLOCK
  CALL OK(l2%GetIndx() .EQ. 3, "l2: tag from Gmsh")
END BLOCK

! Test 3: the model has two curves
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=1)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "two curves in the model")
END BLOCK

ierr = gmsh%Finalize()
END PROGRAM main
