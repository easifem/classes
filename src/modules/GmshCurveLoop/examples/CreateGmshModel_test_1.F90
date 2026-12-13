!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: CreateGmshModel of GmshCurveLoop adds a curve loop to Gmsh
!
! Needs easifemClasses built with USE_GMSH_SDK.
! The model is a unit square: 4 points, 4 lines.
! Loop 1 has a given tag. Loop 2 has indx = 0, so Gmsh picks the tag
! and CreateGmshModel stores it in the object.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
INTEGER(I4B) :: ierr
REAL(DFP), PARAMETER :: lc = 0.5_DFP

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%model%add("CreateGmshModel_test_1")

ierr = gmsh%model%geo%addPoint(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=1)
ierr = gmsh%model%geo%addPoint(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=2)
ierr = gmsh%model%geo%addPoint(x=1.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=3)
ierr = gmsh%model%geo%addPoint(x=0.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=4)
ierr = gmsh%model%geo%addLine(1, 2, 1)
ierr = gmsh%model%geo%addLine(2, 3, 2)
ierr = gmsh%model%geo%addLine(3, 4, 3)
ierr = gmsh%model%geo%addLine(4, 1, 4)

! Test 1: loop with a given tag keeps its tag
BLOCK
  TYPE(GmshCurveLoop_) :: loop
  INTEGER(I4B) :: stag
  CALL loop%Initiate(curveId=[1, 2, 3, 4], indx=1, reorient=math%no)
  CALL loop%CreateGmshModel(gmsh=gmsh)
  CALL OK(loop%GetIndx() .EQ. 1, "given tag: indx stays 1")
  stag = gmsh%model%geo%addPlaneSurface([loop%GetIndx()], 1)
  CALL OK(stag .EQ. 1, "plane surface on loop 1 created")
END BLOCK

! Test 2: loop with indx = 0 gets a new positive tag from Gmsh
BLOCK
  TYPE(GmshCurveLoop_) :: loop
  CALL loop%Initiate(curveId=[1, 2, 3, 4], indx=0, reorient=math%no)
  CALL loop%CreateGmshModel(gmsh=gmsh)
  CALL OK(loop%GetIndx() .GT. 0, "auto tag: indx is positive")
  CALL OK(loop%GetIndx() .NE. 1, "auto tag: differs from loop 1")
END BLOCK

! Test 3: a loop without curves does nothing
BLOCK
  TYPE(GmshCurveLoop_) :: loop
  CALL loop%SetIndx(indx=0)
  CALL loop%CreateGmshModel(gmsh=gmsh)
  CALL OK(loop%GetIndx() .EQ. 0, "no curves: indx unchanged")
END BLOCK

ierr = gmsh%model%geo%synchronize()
CALL OK(ierr .EQ. 0, "synchronize")

ierr = gmsh%Finalize()

END PROGRAM main
