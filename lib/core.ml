type ndfa = {
  state_c : int ;
  letters_c : int ;
  initials : int list ;
  finals : bool array ;
  delta : int list array array
}
