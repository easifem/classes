!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build the Gmsh model of an earthen dam and mesh it
!
! Generate adds the points, lines and plane surfaces to the built-in
! geometry, synchronizes it, adds the physical groups, makes a 2D
! mesh and writes it to the file named in the TOML config.
!
! The table [dam] of GmshEarthenDamMesh2.toml has 4 points, 4 lines,
! 1 plane surface, the physical surface "dam" and the physical lines
! "base" and "upstream". The mesh file is EarthenDamMesh2_test.msh.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshEarthenDamMesh2_Class, ONLY: GmshEarthenDamMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshEarthenDamMesh2.toml"
CHARACTER(*), PARAMETER :: meshfile = "EarthenDamMesh2_test.msh"
TYPE(Gmsh_) :: gmsh
TYPE(GmshEarthenDamMesh2_) :: obj
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%model%Add("dam")

CALL obj%ImportFromToml(tomlName="dam", filename=filename)
CALL obj%Generate(gmsh=gmsh)

! Test 1: the geometry entities
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)

  ierr = gmsh%model%GetEntities(dimTags=dimTags, DIM=0_I4B)
  CALL OK(SIZE(dimTags, 2) .EQ. 4_I4B, "4 points")
  ierr = gmsh%model%GetEntities(dimTags=dimTags, DIM=1_I4B)
  CALL OK(SIZE(dimTags, 2) .EQ. 4_I4B, "4 lines")
  ierr = gmsh%model%GetEntities(dimTags=dimTags, DIM=2_I4B)
  CALL OK(SIZE(dimTags, 2) .EQ. 1_I4B, "1 surface")
  CALL OK(dimTags(2, 1) .EQ. 1_I4B, "surface tag is 1")
END BLOCK

! Test 2: the physical groups
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  CHARACTER(64) :: name

  ierr = gmsh%model%GetPhysicalGroups(dimTags=dimTags, DIM=2_I4B)
  CALL OK(SIZE(dimTags, 2) .EQ. 1_I4B, "1 physical surface")
  ierr = gmsh%model%GetPhysicalName(DIM=2_I4B, tag=1_I4B, name=name)
  CALL OK(TRIM(name) .EQ. "dam", "physical surface 1 is dam")

  ierr = gmsh%model%GetPhysicalGroups(dimTags=dimTags, DIM=1_I4B)
  CALL OK(SIZE(dimTags, 2) .EQ. 2_I4B, "2 physical lines")
  ierr = gmsh%model%GetPhysicalName(DIM=1_I4B, tag=2_I4B, name=name)
  CALL OK(TRIM(name) .EQ. "upstream", "physical line 2 is upstream")
END BLOCK

! Test 3: the mesh file is written
BLOCK
  LOGICAL :: isthere

  INQUIRE (file=meshfile, exist=isthere)
  CALL OK(isthere, "mesh file exists")
END BLOCK

CALL obj%DEALLOCATE()
ierr = gmsh%Finalize()

END PROGRAM main
