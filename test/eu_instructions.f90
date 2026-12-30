! Each form of an EU instruction against the 16 bytes that iga64, the assembler of the Intel Graphics Compiler, makes from the
! text beside it (platform gen9). With the name of a file, all instructions are also written there, for make compare-eu.
program test_eu_instructions
  use, intrinsic :: iso_fortran_env, only: int64
  use eu_instructions
  implicit none
  integer :: wrong, file
  character(len=200) :: name
  type(eu_instruction) :: i
  wrong = 0
  call get_command_argument(1, name)
  if (name /= '') open (newunit=file, file=name, access='stream', form='unformatted', status='replace')

  ! (W) mov (8|M0) r2.0<1>:w 0x76543210:v
  i = instruction(eu_mov, lanes_at(2, eu_w), number(int(z'76543210', int64), eu_v))
  i%for_all = .true.
  call check(i, int(z'2040366c00600001', int64), int(z'7654321000000000', int64))
  ! (W) or (1|M0) cr0.0<1>:ud cr0.0<0;1,0>:ud 0x80:ud {Switch}
  i = instruction(eu_or, control(1), control(0), number(128_int64, eu_ud))
  i%lanes = 1
  i%for_all = .true.
  i%switches = .true.
  call check(i, int(z'3000000400008006', int64), int(z'0000008006001000', int64))
  ! (W) mov (1|M0) r5.0<1>:q 0x123456789:q
  i = instruction(eu_mov, lanes_at(5, eu_q), number(int(z'123456789', int64), eu_q))
  i%lanes = 1
  i%for_all = .true.
  call check(i, int(z'20a04f2c00000001', int64), int(z'0000000123456789', int64))

  ! mov (8|M0) r6.0<1>:q r4.0<8;8,1>:d
  call check(instruction(eu_mov, lanes_at(6, eu_q), lanes_at(4, eu_d)), &
             int(z'20c00b2800600001', int64), int(z'00000000008d0080', int64))
  ! mov (8|M0) r8.0<1>:d r6.0<8;4,2>:d
  call check(instruction(eu_mov, lanes_at(8, eu_d), low_halves_at(6, eu_d)), &
             int(z'21000a2800600001', int64), int(z'00000000008a00c0', int64))
  ! mov (8|M0) r8.0<1>:f r9.0<8;8,1>:d
  call check(instruction(eu_mov, lanes_at(8, eu_f), lanes_at(9, eu_d)), &
             int(z'21000ae800600001', int64), int(z'00000000008d0120', int64))
  ! mov (8|M0) r8.0<1>:f -r9.0<8;8,1>:f
  call check(instruction(eu_mov, lanes_at(8, eu_f), negated(lanes_at(9, eu_f))), &
             int(z'21003ae800600001', int64), int(z'00000000008d4120', int64))

  ! (W) shl (1|M0) r3.0<1>:d r0.1<0;1,0>:d 3:d
  i = instruction(eu_shl, lanes_at(3, eu_d), one_at(0, 4, eu_d), number(3_int64, eu_d))
  i%lanes = 1
  i%for_all = .true.
  call check(i, int(z'20600a2c00000009', int64), int(z'000000030e000004', int64))
  ! (W) add (8|M0) r4.0<1>:d r3.0<0;1,0>:d r2.0<8;8,1>:w
  i = instruction(eu_add, lanes_at(4, eu_d), one_at(3, 0, eu_d), lanes_at(2, eu_w))
  i%for_all = .true.
  call check(i, int(z'20800a2c00600040', int64), int(z'008d00401a000060', int64))
  ! shl (8|M0) r6.0<1>:q r6.0<4;4,1>:q 2:d
  call check(instruction(eu_shl, lanes_at(6, eu_q), lanes_at(6, eu_q), number(2_int64, eu_d)), &
             int(z'20c04b2800600009', int64), int(z'000000020e6900c0', int64))
  ! add (8|M0) r6.0<1>:q r6.0<4;4,1>:q r1.0<0;1,0>:q
  call check(instruction(eu_add, lanes_at(6, eu_q), lanes_at(6, eu_q), one_at(1, 0, eu_q)), &
             int(z'20c04b2800600040', int64), int(z'000000204a6900c0', int64))
  ! add (8|M0) r6.0<1>:f r7.0<8;8,1>:f -r8.0<8;8,1>:f
  call check(instruction(eu_add, lanes_at(6, eu_f), lanes_at(7, eu_f), negated(lanes_at(8, eu_f))), &
             int(z'20c03ae800600040', int64), int(z'008d41003a8d00e0', int64))
  ! mul (8|M0) r11.0<1>:d r10.0<8;8,1>:d 0x7:d
  call check(instruction(eu_mul, lanes_at(11, eu_d), lanes_at(10, eu_d), number(7_int64, eu_d)), &
             int(z'21600a2800600041', int64), int(z'000000070e8d0140', int64))
  ! mul (8|M0) r11.0<1>:f r10.0<8;8,1>:f 0x40000000:f
  call check(instruction(eu_mul, lanes_at(11, eu_f), lanes_at(10, eu_f), number(int(z'40000000', int64), eu_f)), &
             int(z'21603ae800600041', int64), int(z'400000003e8d0140', int64))
  ! and (8|M0) r11.0<1>:ud r10.0<8;8,1>:ud r12.0<8;8,1>:ud
  call check(instruction(eu_and, lanes_at(11, eu_ud), lanes_at(10, eu_ud), lanes_at(12, eu_ud)), &
             int(z'2160020800600005', int64), int(z'008d0180028d0140', int64))
  ! xor (8|M0) r11.0<1>:ud r10.0<8;8,1>:ud 0xffffffff:ud
  call check(instruction(eu_xor, lanes_at(11, eu_ud), lanes_at(10, eu_ud), number(-1_int64, eu_ud)), &
             int(z'2160020800600007', int64), int(z'ffffffff068d0140', int64))
  ! asr (8|M0) r11.0<1>:d r10.0<8;8,1>:d 3:d
  call check(instruction(eu_asr, lanes_at(11, eu_d), lanes_at(10, eu_d), number(3_int64, eu_d)), &
             int(z'21600a280060000c', int64), int(z'000000030e8d0140', int64))
  ! shr (8|M0) r11.0<1>:ud r10.0<8;8,1>:ud r1.4<0;1,0>:ud
  call check(instruction(eu_shr, lanes_at(11, eu_ud), lanes_at(10, eu_ud), one_at(1, 16, eu_ud)), &
             int(z'2160020800600008', int64), int(z'00000030028d0140', int64))

  ! cmp (8|M0) (lt)f0.0 null<1>:f r10.0<8;8,1>:f r11.0<8;8,1>:f
  i = instruction(eu_cmp, nothing(eu_f), lanes_at(10, eu_f), lanes_at(11, eu_f))
  i%condition = when_less
  call check(i, int(z'20003ae005600010', int64), int(z'008d01603a8d0140', int64))
  ! cmp (8|M0) (ge)f0.0 null<1>:q r10.0<4;4,1>:q 9:d
  i = instruction(eu_cmp, nothing(eu_q), lanes_at(10, eu_q), number(9_int64, eu_d))
  i%condition = when_greater_equal
  call check(i, int(z'20004b2004600010', int64), int(z'000000090e690140', int64))
  ! (f0.0) sel (8|M0) r8.0<1>:f r9.0<8;8,1>:f r10.0<8;8,1>:f
  i = instruction(eu_sel, lanes_at(8, eu_f), lanes_at(9, eu_f), lanes_at(10, eu_f))
  i%is_conditional = .true.
  call check(i, int(z'21003ae800610002', int64), int(z'008d01403a8d0120', int64))
  ! (f0.0) if (8|M0), 48 bytes to the place behind else, 64 to endif
  i = instruction(eu_if, nothing(eu_ud), nothing(eu_ud))
  i%is_conditional = .true.
  i%jump = 48
  i%join = 64
  call check(i, int(z'20000e0000610022', int64), int(z'0000003000000040', int64))
  ! else (8|M0), 32 bytes to endif
  i = instruction(eu_else, nothing(eu_ud), nothing(eu_ud))
  i%jump = 32
  i%join = 32
  call check(i, int(z'20000e0000600024', int64), int(z'0000002000000020', int64))
  ! endif (8|M0), 16 bytes to the next instruction
  i = instruction(eu_endif, nothing(eu_ud), nothing(eu_ud))
  i%jump = 16
  call check(i, int(z'2000000000600025', int64), int(z'000000100e000000', int64))

  ! send (8|M0) r9 r6 0xC 0x041401FF: a64 dword gathering read
  call check(message(lanes_at(9, eu_ud), read_lanes(4)), int(z'212002080c600031', int64), int(z'041401ff060000c0', int64))
  ! send (8|M0) r10 r6 0xC 0x042402FF: a64 qword gathering read
  call check(message(lanes_at(10, eu_ud), read_lanes(8)), int(z'214002080c600031', int64), int(z'042402ff060000c0', int64))
  ! send (8|M0) null r6 0xC 0x060681FF: a64 dword scattering write
  call check(message(nothing(eu_ud), write_lanes(4)), int(z'200002000c600031', int64), int(z'060681ff060000c0', int64))
  ! send (8|M0) null r6 0xC 0x080682FF: a64 qword scattering write
  call check(message(nothing(eu_ud), write_lanes(8)), int(z'200002000c600031', int64), int(z'080682ff060000c0', int64))
  ! (W) send (8|M0) null r127 0x27 0x02000010 {EOT}
  i = instruction(eu_send, nothing(eu_ud), one_at(127, 0, eu_ud))
  i%for_all = .true.
  i%unit = to_spawner
  i%message = end_message()
  i%is_last = .true.
  call check(i, int(z'2000020407600031', int64), int(z'8200001006000fe0', int64))
  if (wrong > 0) stop 1

contains

  function instruction(code, to, x, y) result(i)
    integer, intent(in) :: code
    type(eu_operand), intent(in) :: to, x
    type(eu_operand), intent(in), optional :: y
    type(eu_instruction) :: i
    i%code = code
    i%to = to
    i%x = x
    if (present(y)) i%y = y
  end function instruction

  function message(to, what) result(i)
    type(eu_operand), intent(in) :: to
    integer, intent(in) :: what
    type(eu_instruction) :: i
    i = instruction(eu_send, to, one_at(6, 0, eu_ud))
    i%unit = to_memory
    i%message = what
  end function message

  function control(step) result(o)
    integer, intent(in) :: step
    type(eu_operand) :: o
    o%register = r_control
    o%step = step
  end function control

  subroutine check(i, low, high)
    type(eu_instruction), intent(in) :: i
    integer(int64), intent(in) :: low, high
    integer(int64) :: a, b
    call encode_instruction(i, a, b)
    if (name /= '') write (file) a, b
    if (a == low .and. b == high) return
    wrong = wrong + 1
    print '(a,i0,4(1x,z16.16))', 'instruction ', i%code, a, b, low, high
  end subroutine check

end program test_eu_instructions
