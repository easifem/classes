!> author: Shion Shimizu
! date: 2026-12-22
! summary: Optimize the mesh of a rectangle with Laplace smoothing
!
! The test meshes the rectangle [0, 2] x [0, 1] (OpenCASCADE kernel,
! mesh size 0.2) and smooths the mesh with the Gmsh method "Laplace2D",
! once for all the entities and once for the rectangle only.
!
! The gmsh 5.0 C function gmshModelMeshOptimize has the argument quality
! (#1933). Only the HXT optimizer uses it, so this test also passes with
! the old binding; it checks that Optimize works with gmsh 5.0.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
INTEGER(I4B) :: ierr, tag

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%option%SetNumber(name="Mesh.MeshSizeMax", VALUE=0.2_DFP)
ierr = gmsh%model%Add("Optimize_test")

tag = gmsh%model%occ%AddRectangle(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                                  dx=2.0_DFP, dy=1.0_DFP, &
                                  roundedRadius=0.0_DFP)
ierr = gmsh%model%occ%Synchronize()
ierr = gmsh%model%mesh%Generate(dim=2)

! Test 1: all the entities
ierr = gmsh%model%mesh%Optimize(method="Laplace2D", force=0, niter=1, &
                                dimTags=[INTEGER(I4B) ::])
CALL OK(ierr .EQ. 0, "Optimize (all entities): no error")

! Test 2: the rectangle only
ierr = gmsh%model%mesh%Optimize(method="Laplace2D", force=0, niter=2, &
                                dimTags=[2, tag])
CALL OK(ierr .EQ. 0, "Optimize (rectangle): no error")

ierr = gmsh%Finalize()
END PROGRAM main
