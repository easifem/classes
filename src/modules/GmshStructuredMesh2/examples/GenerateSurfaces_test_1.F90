!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add the surfaces of a 3 x 2 grid to a Gmsh model
!
! GenerateSurfaces adds one curve loop and one transfinite plane
! surface for each cell of the grid. If recombineAll is true it also
! asks Gmsh to recombine the triangles into quadrangles. Call
! GeneratePoints and GenerateCurves first. The routine does not
! synchronize the model.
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

TYPE(GmshStructuredMesh2_) :: obj
TYPE(Gmsh_) :: gmsh
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(filename="GenerateSurfaces_test_1.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[3, 5], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[4])

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("GenerateSurfaces_test_1")

CALL obj%GeneratePoints(gmsh)
CALL obj%GenerateCurves(gmsh)
CALL obj%GenerateSurfaces(gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 1: the model has 2 surfaces with tags 1 and 2
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=2)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "2 surfaces")
  CALL OK(ALL(dimTags(2, :) .EQ. [1, 2]), "tags 1 and 2")
END BLOCK

ierr = gmsh%Finalize()
CALL obj%DEALLOCATE()
END PROGRAM main
