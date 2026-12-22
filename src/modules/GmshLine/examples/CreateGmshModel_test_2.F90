!> author: Shion Shimizu
! date: 2026-12-22
! summary: Lines without a tag get different tags from Gmsh
!
! A new line has the end points 0 and the tag 0. Two lines that get
! only their end points (SetPointId) then get different tags from
! Gmsh, and both are in the model. A debug build reports an error for
! a line whose end points are not set.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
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
ierr = gmsh%model%Add("CreateGmshModel_test_2")

! three points: (0,0,0), (1,0,0), (1,1,0)
ierr = gmsh%model%geo%AddPoint(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=1)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=2)
ierr = gmsh%model%geo%AddPoint(x=1.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=0.5_DFP, tag=3)

! Test 1: the defaults of a new line
BLOCK
  CALL OK(ALL(l1%GetPointId() .EQ. [0, 0]), "l1: default pointId")
  CALL OK(l1%GetIndx() .EQ. 0, "l1: default indx")
END BLOCK

! two lines that get only their end points
CALL l1%SetPointId([1, 2])
CALL l2%SetPointId([2, 3])
CALL l1%CreateGmshModel(gmsh=gmsh)
CALL l2%CreateGmshModel(gmsh=gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 2: the lines get different tags
BLOCK
  CALL OK(l1%GetIndx() .EQ. 1, "l1: tag from Gmsh")
  CALL OK(l2%GetIndx() .EQ. 2, "l2: tag from Gmsh")
END BLOCK

! Test 3: the model has both lines
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=1)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "two lines in the model")
END BLOCK

#ifdef DEBUG_VER
! Test 4: a line without end points is an error in a debug build
BLOCK
  TYPE(GmshLine_) :: l3
  INTEGER(I4B) :: nerr
  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL l3%CreateGmshModel(gmsh=gmsh)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, "l3: debug error")
  CALL e%SetStopOnError(math%yes)
END BLOCK
#endif

ierr = gmsh%Finalize()
END PROGRAM main
