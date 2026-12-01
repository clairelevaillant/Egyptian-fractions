let p n = power 3.0 n;;                            (* defines 3^n *)





type Order = Triangle | Square | Asterisk | Diamond | Starone | Startwo | Starthree

             | RedStartwo | RedStarthree ;;



                                                   (* defines the type Order *)



let print_list l =                                 (* prints the elements

                                                   of an integer list as a set *)

  let rec p_list l = match l with

      []-> failwith("error")

     |[a] -> begin print_int a ; print_string "}" end

     |t::q -> begin print_int t; print_string ","; p_list q end

  in

  begin print_string "{"; p_list l end;;



let X m = (* Main program, returns the list of all the solutions in 2^a.3^b with a<3 *)

 let ct = ref 0 and cc = ref 0 and ceu = ref 0 and ced = ref 0 and cet = ref 0 and

     ca = ref 0 and cd = ref 0

 in

  let S m order =  (* with m the number of variables *)

   let c = ref 0

   in

  let incre()= c:= !(c) +1

   in

   let rec transition (state,n,order) compteur g =



      match (state,n,order) with

              (1,n,_) when n=4 -> begin incre(); let new_f = fun a -> 2::3::(g(a))

                                   in

                                   print_list(new_f(compteur +1));

                                   print_newline() end



             |(2,n,_) when n=4 -> begin incre(); let new_f = fun a -> 2::4::(g(a))

                                  in

                                 print_list(new_f(compteur));

                                 print_newline() end



            |(2,n,Diamond) when n=5 -> begin incre(); let new_f = fun

                          a -> 2::(int_of_float(p(float_of_int(a-compteur))))

                               ::(4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                          in

                          print_list(new_f(compteur +1));

                          print_newline() end





             |(2,n,RedStartwo) when n=5 -> begin incre(); let new_f= fun

                         a -> 4::int_of_float(p(float_of_int(a-compteur)))

                              ::2*int_of_float(p(float_of_int(a-compteur)))::g(a)

                                       in

                                        print_list(new_f(compteur+1));

                                        print_newline() end



             |(2,n,RedStarthree) when n=5 -> begin incre(); let new_f= fun

                         a -> 2::2*int_of_float(p(float_of_int(a-compteur)))

                              ::4*int_of_float(p(float_of_int(a-compteur)))::g(a)

                                       in

                                        print_list(new_f(compteur+1));

                                        print_newline() end



            |(1,n,Starone) when n=6 -> begin incre() ; let new_f = fun

                          a -> 4::(int_of_float(p(float_of_int(a-compteur))))

                          ::(2*int_of_float(p(float_of_int(a-compteur))))

                          ::(4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                           in

                            print_list(new_f(compteur +1));

                            print_newline() end



           |(1,n,Startwo) when n=8 -> begin incre(); let new_f = fun

                          a -> [4;int_of_float(p(float_of_int(a-compteur-1)));

                                2*int_of_float(p(float_of_int(a-compteur-1)));

                                int_of_float(p(float_of_int(a-compteur)));

                                2*int_of_float(p(float_of_int(a-compteur)));

                                4*int_of_float(p(float_of_int(a-compteur)))]@g(a)

                                            in

                                           print_list(new_f(compteur +2));

                                           print_newline() end



           |(1,n,Starthree) when n=8 -> begin incre(); let new_f = fun

                          a -> [2;2*int_of_float(p(float_of_int(a-compteur-1)));

                                4*int_of_float(p(float_of_int(a-compteur-1)));

                                int_of_float(p(float_of_int(a-compteur)));

                                2*int_of_float(p(float_of_int(a-compteur)));

                                4*int_of_float(p(float_of_int(a-compteur)))]@g(a)

                                            in

                                           print_list(new_f(compteur +2));

                                           print_newline() end

          





             |(1,n,Triangle) when n=5 -> let new_f = fun

                              a -> (int_of_float(p(float_of_int(a-compteur))))::g(a)

                               in

                               transition (1,4,Triangle) (compteur+1) new_f



             |(1,n,Square) when n=5 -> let new_f = fun

                           a -> (4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                           in

                           transition (2,4,Asterisk) (compteur +1) new_f



             |(2,n,Asterisk) when n=5  -> let new_f = fun

                          a -> (2*(int_of_float(p(float_of_int(a-compteur)))))::g(a)

                          in

                          transition (2,4,Asterisk) (compteur +1) new_f



             |(2,n,Diamond) when n=6 -> let new_f = fun

                          a -> (int_of_float(p(float_of_int(a-compteur))))

                               ::(4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                           in

                            transition (1,4,Triangle) (compteur +1) new_f



          

             |(1,n,Triangle) when n=6 -> let new_f = fun

                          a -> (int_of_float(p(float_of_int(a-compteur))))::g(a)

                          in

                          transition (1,5,Triangle) (compteur +1) new_f;

                          transition (1,5,Square) (compteur + 1) new_f



             |(2,n,RedStartwo) when n=6 -> let new_f= fun

                        a -> int_of_float(p(float_of_int(a-compteur)))

                              ::2*int_of_float(p(float_of_int(a-compteur)))::g(a)

                                      in

                                       transition (2,n-2,Asterisk) (compteur+2) new_f



             |(2,n,RedStarthree) when n=6 -> let new_f = fun

                        a -> 2*int_of_float(p(float_of_int(a-compteur)))::

                             4*int_of_float(p(float_of_int(a-compteur)))::g(a)

                                   in

                                  transition (1,n-2,Triangle) (compteur+1) new_f



             |(2,n,Diamond) when n=7 -> let new_f = fun

                          a -> (int_of_float(p(float_of_int(a-compteur))))

                               ::(4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                          in

                          transition (1,5,Triangle) (compteur +1) new_f;

                          transition (1,5,Square) (compteur +1) new_f



             |(1,n,Starone) when n=7 -> let new_f = fun

                          a -> [int_of_float(p(float_of_int(a-compteur)));

                                2*int_of_float(p(float_of_int(a-compteur)));

                                4*int_of_float(p(float_of_int(a-compteur)))]@(g(a))

                          in

                          transition (2,n-3,Asterisk) (compteur+2) new_f



             |(2,n,RedStarthree) when n=7 -> let new_f = fun

                        a -> 2*int_of_float(p(float_of_int(a-compteur)))::

                             4*int_of_float(p(float_of_int(a-compteur)))::g(a)

                                   in

                                  transition (1,n-2,Triangle) (compteur+1) new_f;

                                  transition (1,n-2,Square) (compteur+1) new_f



             |(1,n,Triangle) when (n=7 or n=8) -> let new_f = fun

                          a -> (int_of_float(p(float_of_int(a-compteur))))::g(a)

                          in

                          transition (1,n-1,Triangle) (compteur +1) new_f;

                          transition (1,n-1,Square) (compteur +1) new_f;

                          transition (1,n-1,Starone) (compteur +1) new_f



     

            |(2,n,Diamond) when (n=8 or n=9) -> let new_f = fun

                          a -> (int_of_float(p(float_of_int(a-compteur))))

                               ::(4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                               in

                               transition (1,n-2,Triangle) (compteur +1) new_f;

                               transition (1,n-2,Square) (compteur +1) new_f;

                               transition (1,n-2,Starone) (compteur +1) new_f



            |(2,n,RedStarthree) when (n=8 or n=9) -> let new_f = fun

                        a -> 2*int_of_float(p(float_of_int(a-compteur)))::

                             4*int_of_float(p(float_of_int(a-compteur)))::g(a)

                                   in

                                  transition (1,n-2,Triangle) (compteur+1) new_f;

                                  transition (1,n-2,Square) (compteur+1) new_f;

                                  transition (1,n-2,Starone) (compteur+1) new_f



            |(1,n,Startwo) when n=9 -> let new_f = fun

                          a -> [int_of_float(p(float_of_int(a-compteur-1)));

                                2*int_of_float(p(float_of_int(a-compteur-1)));

                                int_of_float(p(float_of_int(a-compteur)));

                                2*int_of_float(p(float_of_int(a-compteur)));

                                4*int_of_float(p(float_of_int(a-compteur)))]@(g(a))

                                       in

                                        transition (2,n-5, Asterisk) (compteur+3) new_f



            |(1,n,Starthree) when n=9 -> let new_f = fun

                          a -> [2*int_of_float(p(float_of_int(a-compteur-1)));

                                4*int_of_float(p(float_of_int(a-compteur-1)));

                                int_of_float(p(float_of_int(a-compteur)));

                                2*int_of_float(p(float_of_int(a-compteur)));

                                4*int_of_float(p(float_of_int(a-compteur)))]@(g(a))

                                       in

                                        transition (1,n-5,Triangle) (compteur+2) new_f



            |(1,n,Starthree) when n=10 -> let new_f= fun

                         a -> [2*int_of_float(p(float_of_int(a-compteur-1)));

                               4*(int_of_float(p(float_of_int(a-compteur-1))));

                               int_of_float(p(float_of_int(a-compteur)));

                               2*(int_of_float(p(float_of_int(a-compteur))));

                               4*(int_of_float(p(float_of_int(a-compteur))))]@(g(a))

                                   in

                                  transition (1,n-5,Triangle) (compteur +2) new_f;

                                  transition (1,n-5,Square) (compteur +2) new_f



            |(1,n,Starthree) when (n=11 or n=12) -> let new_f = fun

                         a -> [2*int_of_float(p(float_of_int(a-compteur-1)));

                               4*(int_of_float(p(float_of_int(a-compteur-1))));

                               int_of_float(p(float_of_int(a-compteur)));

                               2*(int_of_float(p(float_of_int(a-compteur))));

                               4*(int_of_float(p(float_of_int(a-compteur))))]@(g(a))

                                   in

                                  transition (1,n-5,Triangle) (compteur +2) new_f;

                                  transition (1,n-5,Square) (compteur +2) new_f;

                                  transition (1,n-5,Starone) (compteur +2) new_f



            |(1,n,Triangle) when n>8 -> let new_tr = fun

                          a -> (int_of_float(p(float_of_int(a-compteur))))::g(a)

                                   in

                                  transition (1,n-1,Triangle) (compteur+1) new_tr;

                                  transition (1,n-1,Square) (compteur + 1) new_tr;

                                  transition (1,n-1,Starone) (compteur +1) new_tr;

                                  transition (1,n-1,Startwo) (compteur +1) new_tr;

                                  transition (1,n-1,Starthree) (compteur +1) new_tr



            |(2,n,Asterisk) when n>5 -> let new_as = fun

                          a -> (2*(int_of_float(p(float_of_int(a-compteur)))))::g(a)

                                   in

                                  transition (2,n-1,Asterisk) (compteur +1) new_as;

                                  transition (2,n-1,Diamond) (compteur +1) new_as



            |(2,n,Diamond) when n>9 -> let new_di = fun

                          a -> (int_of_float(p(float_of_int(a-compteur))))

                               ::(4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                                   in

                                  transition (1,n-2,Triangle) (compteur +1) new_di;

                                  transition (1,n-2,Square) (compteur +1) new_di;

                                  transition (1,n-2,Starone) (compteur +1) new_di;

                                  transition (1,n-2,Startwo) (compteur +1) new_di;

                                  transition (1,n-2,Starthree) (compteur +1) new_di



            |(1,n,Square) when n>5 -> let new_sq = fun

                          a -> (4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                                  in

                                 transition(2,n-1,Asterisk) (compteur +1) new_sq;

                                 transition(2,n-1,Diamond) (compteur +1) new_sq



            |(1,n,Starone) when n>7 -> let new_so = fun

                          a -> (int_of_float(p(float_of_int(a-compteur))))

                               ::(2*int_of_float(p(float_of_int(a-compteur))))

                               ::(4*int_of_float(p(float_of_int(a-compteur))))::g(a)

                                   in

                                  transition (2,n-3,Asterisk) (compteur +2) new_so;

                                  transition (2,n-3,Diamond) (compteur +2) new_so



            |(1,n,Startwo) when n>9 -> let new_sd = fun

                          a -> [int_of_float(p(float_of_int(a-compteur-1)));

                               2*(int_of_float(p(float_of_int(a-compteur-1))));

                               int_of_float(p(float_of_int(a-compteur)));

                               2*(int_of_float(p(float_of_int(a-compteur))));

                               4*(int_of_float(p(float_of_int(a-compteur))))]@(g(a))

                                   in

                                  transition (2,n-5,Asterisk) (compteur +3) new_sd;

                                  transition (2,n-5,Diamond) (compteur +3) new_sd;

                                  transition (2,n-5,RedStartwo) (compteur+2) new_sd;

                                  transition (2,n-5,RedStarthree) (compteur+2) new_sd



            |(2,n,RedStartwo) when n>6 -> let new_rd= fun

                         a -> int_of_float(p(float_of_int(a-compteur)))::

                              2*int_of_float(p(float_of_int(a-compteur)))::g(a)

                                   in

                                  transition (2,n-2,Asterisk) (compteur +2) new_rd;

                                  transition (2,n-2,Diamond) (compteur +2) new_rd;

                                  transition (2,n-2,RedStartwo) (compteur+1) new_rd;

                                  transition (2,n-2,RedStarthree) (compteur+1) new_rd



            |(2,n,RedStarthree) when n>9 -> let new_rt = fun

                        a -> 2*int_of_float(p(float_of_int(a-compteur)))::

                             4*int_of_float(p(float_of_int(a-compteur)))::g(a)

                                   in

                                  transition (1,n-2,Triangle) (compteur+1) new_rt;

                                  transition (1,n-2,Square) (compteur+1) new_rt;

                                  transition (1,n-2,Starone) (compteur+1) new_rt;

                                  transition (1,n-2,Startwo) (compteur+1) new_rt;

                                  transition (1,n-2,Starthree) (compteur+1) new_rt



            |(1,n,Starthree) when n>12 -> let new_st = fun

                         a -> [2*int_of_float(p(float_of_int(a-compteur-1)));

                               4*(int_of_float(p(float_of_int(a-compteur-1))));

                               int_of_float(p(float_of_int(a-compteur)));

                               2*(int_of_float(p(float_of_int(a-compteur))));

                               4*(int_of_float(p(float_of_int(a-compteur))))]@(g(a))

                                   in

                                  transition (1,n-5,Triangle) (compteur +2) new_st;

                                  transition (1,n-5,Square) (compteur +2) new_st;

                                  transition (1,n-5,Starone) (compteur +2) new_st;

                                  transition (1,n-5,Startwo) (compteur +2) new_st;

                                  transition (1,n-5,Starthree) (compteur +2) new_st



            |(_,_,_) -> failwith "error"



    in

    match order with

    Triangle -> begin transition (1,m,Triangle) 1

   (fun a-> [int_of_float(p(float_of_int(a)));2*int_of_float(p(float_of_int(a)))]);

    ct:= !c end

   |Square -> begin transition (1,m,Square) 1

   (fun a -> [int_of_float(p(float_of_int(a)));2*int_of_float(p(float_of_int(a)))]);

    cc:= !c end

   |Starone -> begin transition (1,m,Starone) 1

   (fun a -> [int_of_float(p(float_of_int(a)));2*int_of_float(p(float_of_int(a)))]);

    ceu:= !c end

   |Startwo -> begin transition (1,m,Startwo) 1

   (fun a -> [int_of_float(p(float_of_int(a)));2*int_of_float(p(float_of_int(a)))]);

    ced:= !c end

   |Starthree -> begin transition (1,m,Starthree) 1

   (fun a -> [int_of_float(p(float_of_int(a)));2*int_of_float(p(float_of_int(a)))]);

    cet:= !c end

   |Asterisk -> begin transition (2,m,Asterisk) 1

   (fun a -> [2*int_of_float(p(float_of_int(a)));4*int_of_float(p(float_of_int(a)))]);

    ca:= !c end

   |Diamond -> begin transition (2,m,Diamond) 1

   (fun a -> [2*int_of_float(p(float_of_int(a)));4*int_of_float(p(float_of_int(a)))]);

    cd:= !c end

   |_ -> failwith("error")



        in



      S m Triangle; S m Square; S m Starone; S m Startwo; S m Starthree;

           S m Asterisk; S m Diamond;

             let total = !(ct) + !(cc)+ !(ceu)+ !(ced)+ !(cet)+ !(ca)+ !(cd) in

           print_string("There are ");print_int(total);print_string(" solutions");;











