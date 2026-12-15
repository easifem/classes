!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing that Display writes every option
!
! Display writes one line per option: the name of the component, a
! colon and the value. This test reads the lines back from a file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinSolverOpt_) :: obj
INTEGER(I4B) :: unitno

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  engine="NATIVE_SERIAL", p_name=TypePrecondOpt%ilu, bicgstab_ell=7, &
  initx_zeros=.FALSE., sor_omega=1.2_DFP, p_ilu_lfil=11, &
  p_ilu_mbloc=12, p_ilu_fill=13, p_hybrid_maxiter=14, p_hybrid_ell=15, &
  p_hybrid_restart=16, p_is_m=17, p_saamg_unsym=.TRUE., &
  p_adds=.FALSE., p_adds_iter=18)
CALL obj%SetParam(globalNumRow=21, globalNumColumn=22, localNumRow=23, &
                  localNumColumn=24)

OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
CALL obj%Display("LinSolverOpt", unitno=unitno)

! Test 1: general options
BLOCK
  CALL OK(GetText("p_name:") .EQ. ToString(TypePrecondOpt%ilu), "p_name")
  CALL OK(GetText("bicgstab_ell:") .EQ. "7", "bicgstab_ell")
  CALL OK(GetText("initx_zeros:") .EQ. "FALSE", "initx_zeros")
  CALL OK(GetText("sor_omega:") .NE. "", "sor_omega")
END BLOCK

! Test 2: problem sizes
BLOCK
  CALL OK(GetText("globalNumRow:") .EQ. "21", "globalNumRow")
  CALL OK(GetText("globalNumColumn:") .EQ. "22", "globalNumColumn")
  CALL OK(GetText("localNumRow:") .EQ. "23", "localNumRow")
  CALL OK(GetText("localNumColumn:") .EQ. "24", "localNumColumn")
END BLOCK

! Test 3: integer and logical preconditioner parameters
BLOCK
  CALL OK(GetText("ilu_lfil:") .EQ. "11", "ilu_lfil")
  CALL OK(GetText("ilu_mbloc:") .EQ. "12", "ilu_mbloc")
  CALL OK(GetText("ilu_fill:") .EQ. "13", "ilu_fill")
  CALL OK(GetText("hybrid_i:") .EQ. ToString(obj%GetHybridI()), &
          "hybrid_i")
  CALL OK(GetText("hybrid_maxiter:") .EQ. "14", "hybrid_maxiter")
  CALL OK(GetText("hybrid_ell:") .EQ. "15", "hybrid_ell")
  CALL OK(GetText("hybrid_restart:") .EQ. "16", "hybrid_restart")
  CALL OK(GetText("is_m:") .EQ. "17", "is_m")
  CALL OK(GetText("saamg_unsym:") .EQ. "TRUE", "saamg_unsym")
  CALL OK(GetText("adds:") .EQ. "FALSE", "adds")
  CALL OK(GetText("adds_iter:") .EQ. "18", "adds_iter")
END BLOCK

! Test 4: real preconditioner parameters have a value
BLOCK
  CALL OK(GetText("ilu_droptol:") .NE. "", "ilu_droptol")
  CALL OK(GetText("ilu_permtol:") .NE. "", "ilu_permtol")
  CALL OK(GetText("ilu_alpha:") .NE. "", "ilu_alpha")
  CALL OK(GetText("ssor_omega:") .NE. "", "ssor_omega")
  CALL OK(GetText("hybrid_tol:") .NE. "", "hybrid_tol")
  CALL OK(GetText("hybrid_omega:") .NE. "", "hybrid_omega")
  CALL OK(GetText("is_alpha:") .NE. "", "is_alpha")
  CALL OK(GetText("sainv_drop:") .NE. "", "sainv_drop")
  CALL OK(GetText("saamg_theta:") .NE. "", "saamg_theta")
  CALL OK(GetText("iluc_drop:") .NE. "", "iluc_drop")
  CALL OK(GetText("iluc_rate:") .NE. "", "iluc_rate")
END BLOCK

CLOSE (unitno)
CALL obj%DEALLOCATE()

CONTAINS

! Returns the text after label, blank if no line starts with label
FUNCTION GetText(label) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: label
  !! start of the line to find
  CHARACTER(256) :: ans
  !! rest of the line without leading blanks
  INTEGER(I4B) :: ios
  CHARACTER(256) :: line, iomsg

  ans = ""
  REWIND (unitno)
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    line = ADJUSTL(line)
    IF (INDEX(line, label) .EQ. 1) THEN
      ans = ADJUSTL(line(LEN(label) + 1:))
      EXIT readLines
    END IF
  END DO readLines
END FUNCTION GetText

END PROGRAM main
