module FLAGS

  ! A place to store stuff for anybody to look at them

  implicit NONE
  public

  character, parameter :: Pierce_A_Encoding = 'A' ! IBM A-chain %)#&@
  character, parameter :: Pierce_H_Encoding = 'H' ! IBM H-chain ()=+'
  character, parameter :: SIMH_Encoding = 'S'
  character:: Encoding = SIMH_Encoding

  ! Mutable encodings:       A   H   S
  character :: At = '@'   !  @   '   @
  character :: Dev = '%'  !  %   (   %
  character :: GM = '"'   !  }   }   "
  character :: Hash = '#' !  #   =   #
  character :: Plus = '&' !  &   +   $
  ! Naming this alias Encodings like BCD_TO_ASCII_M's parameter crashes
  ! gfortran 16 when another module imports LEXER.
  character(len=5) :: FlagEncodings
  equivalence ( FlagEncodings(1:1),at ), ( FlagEncodings(2:2),dev), &
    &         ( FlagEncodings(3:3),gm ), ( FlagEncodings(4:4),hash ), &
    &         ( FlagEncodings(5:5),plus )

  character(len=6) :: Traces ! Trace triggers

end module FLAGS
