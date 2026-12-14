!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add Gmsh points to a Gmsh model
!
! CreateGmshModel adds the point to the built-in (geo) kernel of Gmsh.
! A point with indx > 0 keeps its tag. A point with indx = 0 gets the
! tag that Gmsh chooses, and CreateGmshModel stores it in indx.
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
ierr = gmsh%model%Add("GmshPoint_test")

CALL p1%Initiate(x=1.0_DFP, y=2.0_DFP, z=0.0_DFP, &
                 meshSize=0.5_DFP, indx=5)
CALL p2%Initiate(x=3.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                 meshSize=0.5_DFP, indx=0)

CALL p1%CreateGmshModel(gmsh=gmsh)
CALL p2%CreateGmshModel(gmsh=gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 1: a point with a tag keeps it
BLOCK
  CALL OK(p1%GetIndx() .EQ. 5, "p1: tag kept")
END BLOCK

! Test 2: a point without a tag gets the next free tag
BLOCK
  CALL OK(p2%GetIndx() .EQ. 6, "p2: tag from Gmsh")
END BLOCK

! Test 3: the model has two points
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=0)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "two points in the model")
END BLOCK

! Test 4: Gmsh has the coordinates of p1
BLOCK
  REAL(DFP), ALLOCATABLE :: coord(:)
  REAL(DFP) :: noParam(0)
  coord = gmsh%model%GetValue(dim=0, tag=5, parametricCoord=noParam)
  CALL OK(SIZE(coord) .EQ. 3, "p1: coord size")
  CALL OK(ABS(coord(1) - 1.0_DFP) .LT. tol, "p1: x in model")
  CALL OK(ABS(coord(2) - 2.0_DFP) .LT. tol, "p1: y in model")
END BLOCK

ierr = gmsh%Finalize()
END PROGRAM main
