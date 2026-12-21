!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Largest number of nodes of the boundary conditions
!
! u (see AbstractNodeField_bc_test.toml) has Dirichlet BCs with 2 and 2
! nodes, Neumann BCs with 2 and 3 nodes and point Neumann BCs with 1
! node each. The external list extDBC has one Dirichlet BC on lines 1
! and 2; node 2 is on both lines and is counted twice, so it has 5.
!
!- GetMaxTotalNodeNumForBC returns the largest number of nodes of the
!  BCs of u. The first call computes and stores it.
!- SetMaxTotalNodeNumForBC(dbcVec) also takes the BCs of dbcVec.
!- v reads its BCs a second time, from the table more. The stored value
!  is computed again and counts the new BC with 5 nodes.

PROGRAM main
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldReadBCFromToml
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBCDeallocate
USE DirichletBC_Class, ONLY: DirichletBCImportFromToml
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bcFileName = "AbstractNodeField_bc_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u, v
TYPE(DirichletBCPointer_), ALLOCATABLE :: extDBC(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=bcFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=bcFileName, tomlName="u")
CALL DirichletBCImportFromToml(obj=extDBC, dom=dom, tomlName="extDBC", &
                               filename=bcFileName)

! Test 1: largest number of nodes of the BCs of u
BLOCK
  CALL OK(u%GetMaxTotalNodeNumForBC() .EQ. 3, &
          "GetMaxTotalNodeNumForBC: BCs of u")
  CALL OK(u%isMaxTotalNodeNumForBCSet, &
          "GetMaxTotalNodeNumForBC: value is stored")
  CALL OK(u%GetMaxTotalNodeNumForBC() .EQ. 3, &
          "GetMaxTotalNodeNumForBC: second call")
END BLOCK

! Test 2: take also an external vector of Dirichlet BCs
BLOCK
  CALL u%SetMaxTotalNodeNumForBC(dbcVec=extDBC)
  CALL OK(u%GetMaxTotalNodeNumForBC() .EQ. 5, &
          "SetMaxTotalNodeNumForBC(dbcVec)")
END BLOCK

! Test 3: Deallocate resets the stored value
BLOCK
  CALL u%DEALLOCATE()
  CALL OK(.NOT. u%isMaxTotalNodeNumForBCSet, "DEALLOCATE: not set")
  CALL OK(u%maxTotalNodeNumForBC .EQ. 0, "DEALLOCATE: value is zero")
END BLOCK

! Test 4: boundary conditions added after the value is stored
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node

  CALL v%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        filename=bcFileName, tomlName="u")
  CALL OK(v%GetMaxTotalNodeNumForBC() .EQ. 3, "before the new BC")

  CALL GetValue(table=table, filename=bcFileName)
  node => NULL()
  CALL toml_get(table, "more", node, requested=math%no)
  CALL AbstractNodeFieldReadBCFromToml(obj=v, table=node)
  CALL OK(v%GetMaxTotalNodeNumForBC() .EQ. 5, "after the new BC")
  CALL v%DEALLOCATE()
  node => NULL()
END BLOCK

CALL DirichletBCDeallocate(extDBC)
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
