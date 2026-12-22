!> author: Shion Shimizu
! date: 2026-12-22
! summary: GetIndx returns the integer tag of the surface
!
! GetIndx returns the tag of the surface as INTEGER(I4B), so it can be
! passed to a Gmsh function that takes tags. Here the tag of a unit
! square goes into a physical group.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 0.5_DFP, zero = 0.0_DFP, one = 1.0_DFP
TYPE(Gmsh_) :: gmsh
TYPE(GmshCurveLoop_) :: outerloop
TYPE(GmshCurveLoopPointer_) :: innerloops(0)
TYPE(GmshPlaneSurface_) :: obj
INTEGER(I4B) :: ierr, groupTag

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("GetIndx_test")

! unit square: points 1 to 4, lines 1 to 4
ierr = gmsh%model%geo%AddPoint(zero, zero, zero, h, 1_I4B)
ierr = gmsh%model%geo%AddPoint(one, zero, zero, h, 2_I4B)
ierr = gmsh%model%geo%AddPoint(one, one, zero, h, 3_I4B)
ierr = gmsh%model%geo%AddPoint(zero, one, zero, h, 4_I4B)
ierr = gmsh%model%geo%AddLine(1_I4B, 2_I4B, 1_I4B)
ierr = gmsh%model%geo%AddLine(2_I4B, 3_I4B, 2_I4B)
ierr = gmsh%model%geo%AddLine(3_I4B, 4_I4B, 3_I4B)
ierr = gmsh%model%geo%AddLine(4_I4B, 1_I4B, 4_I4B)

CALL outerloop%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, &
                        reorient=.FALSE.)
CALL obj%Initiate(outerloop=outerloop, innerloops=innerloops, &
                  indx=5_I4B)
CALL obj%CreateGmshModel(gmsh=gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 1: the tag is an integer
BLOCK
  CALL OK(obj%GetIndx() .EQ. 5, "surface: tag")
END BLOCK

! Test 2: the tag goes to a Gmsh function that takes integer tags
groupTag = gmsh%model%AddPhysicalGroup(dim=2, tags=[obj%GetIndx()])

BLOCK
  INTEGER(I4B), ALLOCATABLE :: tags(:)
  CALL OK(groupTag .GT. 0, "physical group added")
  ierr = gmsh%model%GetEntitiesForPhysicalGroup(dim=2, tag=groupTag, &
                                                tags=tags)
  CALL OK(ierr .EQ. 0, "GetEntitiesForPhysicalGroup: no error")
  CALL OK(SIZE(tags) .EQ. 1, "group has one surface")
  CALL OK(tags(1) .EQ. obj%GetIndx(), "group holds the surface")
END BLOCK

ierr = gmsh%Finalize()
END PROGRAM main
