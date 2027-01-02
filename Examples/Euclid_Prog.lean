import Examples.Mod_Proof
import Examples.Euclid_Proof

namespace Monda

def euclid_program : Program := #build_program [euclid_u32, mod_u32]

theorem euclid_program_satisfies (e : Endian)
: euclid_program.Satisfies e (#program_specs euclid_program)
:= by
  link_program

#print axioms euclid_program_satisfies

end Monda
