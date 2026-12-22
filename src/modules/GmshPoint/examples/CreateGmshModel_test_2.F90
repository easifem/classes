!> author: Shion Shimizu
! date: 2026-12-22
! summary: Points without a tag get different tags from Gmsh
!
! A new point has indx = 0 and meshSize = 0. CreateGmshModel then lets
! Gmsh choose the tag, so two new points get different tags and both
! are in the model. meshSize = 0 adds no mesh size constraint.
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

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Gmsh_) :: gmsh
TYPE(GmshPoint_) :: p1, p2
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("CreateGmshModel_test_2")

! two points set by hand, without Initiate
CALL p1%SetX(0.0_DFP)
CALL p2%SetX(1.0_DFP)

! Test 1: the defaults ask Gmsh to choose
BLOCK
  CALL OK(p1%GetIndx() .EQ. 0, "p1: default indx")
  CALL OK(ABS(p1%GetMeshSize()) .LT. tol, "p1: default meshSize")
END BLOCK

CALL p1%CreateGmshModel(gmsh=gmsh)
CALL p2%CreateGmshModel(gmsh=gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 2: the points get different tags
BLOCK
  CALL OK(p1%GetIndx() .EQ. 1, "p1: tag from Gmsh")
  CALL OK(p2%GetIndx() .EQ. 2, "p2: tag from Gmsh")
END BLOCK

! Test 3: the model has both points
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=0)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "two points in the model")
END BLOCK

! Test 4: Gmsh has the coordinates of p2
BLOCK
  REAL(DFP), ALLOCATABLE :: coord(:)
  REAL(DFP) :: noParam(0)
  coord = gmsh%model%GetValue(dim=0, tag=2, parametricCoord=noParam)
  CALL OK(SIZE(coord) .EQ. 3, "p2: coord size")
  CALL OK(ABS(coord(1) - 1.0_DFP) .LT. tol, "p2: x in model")
END BLOCK

ierr = gmsh%Finalize()
END PROGRAM main
