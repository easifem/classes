!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Generate the mesh of a 3 x 2 grid and write it to a file
!
! Generate adds the points, curves and surfaces to the built-in (geo)
! kernel of Gmsh, synchronizes the model, meshes it in 2D and writes
! the file obj%filename. Initialize Gmsh and add an empty model
! first: the routine expects the tags of points, curves and surfaces
! to start at 1.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshFile = "Generate_test_1.msh"
TYPE(GmshStructuredMesh2_) :: obj
TYPE(Gmsh_) :: gmsh
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(filename=mshFile, &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[3, 5], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[4])

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("Generate_test_1")

CALL obj%Generate(gmsh)

! Test 1: the model has 6 points, 7 curves and 2 surfaces
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=0)
  CALL OK(SIZE(dimTags, 2) .EQ. 6, "6 points")
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=1)
  CALL OK(SIZE(dimTags, 2) .EQ. 7, "7 curves")
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=2)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "2 surfaces")
END BLOCK

! Test 2: the mesh file is written
BLOCK
  LOGICAL :: isok
  INQUIRE (file=mshFile, exist=isok)
  CALL OK(isok, "mesh file exists")
END BLOCK

ierr = gmsh%Finalize()
CALL obj%DEALLOCATE()
END PROGRAM main
