open! Core
open! Bonsai_web
open Bonsai.Let_syntax

module Offering = struct
  type t =
    { class_code : string
    ; course_title : string
    ; instructor_name : string
    ; term_code : string
    ; term_label : string
    ; sections : string list
    ; grade_counts : (string * int) list
    ; total_count : int
    ; fail_count : int
    ; fail_rate : float
    ; left_skew_score : float
    ; mean_gpa : float option
    }
  [@@deriving sexp]
end

module Professor = struct
  type t =
    { name : string
    ; terms : Offering.t list
    }
  [@@deriving sexp]
end

module Class_entry = struct
  type t =
    { class_code : string
    ; title : string
    ; professors : Professor.t list
    }
  [@@deriving sexp]
end

module App_data = struct
  type t =
    { top_fail : Offering.t list
    ; top_left_skew : Offering.t list
    ; top_low_gpa : Offering.t list
    ; classes : Class_entry.t list
    }
  [@@deriving sexp]
end

let blob_data = [%blob "app_data.json"]

let offering_of_json json =
  let open Yojson.Safe.Util in
  let mean_gpa =
    match json |> member "mean_gpa" with
    | `Null -> None
    | value -> Some (to_float value)
  in
  { Offering.class_code = json |> member "class_code" |> to_string
  ; course_title = json |> member "course_title" |> to_string
  ; instructor_name = json |> member "instructor_name" |> to_string
  ; term_code = json |> member "term_code" |> to_string
  ; term_label = json |> member "term_label" |> to_string
  ; sections = json |> member "sections" |> to_list |> List.map ~f:to_string
  ; grade_counts =
      json
      |> member "grade_counts"
      |> to_assoc
      |> List.map ~f:(fun (grade, count) -> grade, to_int count)
      |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
  ; total_count = json |> member "total_count" |> to_int
  ; fail_count = json |> member "fail_count" |> to_int
  ; fail_rate = json |> member "fail_rate" |> to_float
  ; left_skew_score = json |> member "left_skew_score" |> to_float
  ; mean_gpa
  }
;;

let professor_of_json json =
  let open Yojson.Safe.Util in
  { Professor.name = json |> member "name" |> to_string
  ; terms = json |> member "terms" |> to_list |> List.map ~f:offering_of_json
  }
;;

let class_entry_of_json json =
  let open Yojson.Safe.Util in
  { Class_entry.class_code = json |> member "class_code" |> to_string
  ; title = json |> member "title" |> to_string
  ; professors = json |> member "professors" |> to_list |> List.map ~f:professor_of_json
  }
;;

let app_data =
  let open Yojson.Safe.Util in
  let json = Yojson.Safe.from_string blob_data in
  { App_data.top_fail = json |> member "top_fail" |> to_list |> List.map ~f:offering_of_json
  ; top_left_skew = json |> member "top_left_skew" |> to_list |> List.map ~f:offering_of_json
  ; top_low_gpa = json |> member "top_low_gpa" |> to_list |> List.map ~f:offering_of_json
  ; classes = json |> member "classes" |> to_list |> List.map ~f:class_entry_of_json
  }
;;

let format_pct value = Printf.sprintf "%.1f%%" (value *. 100.)
let format_gpa = function | None -> "n/a" | Some gpa -> Printf.sprintf "%.2f" gpa

let department_of_class_code class_code =
  match String.rsplit2 class_code ~on:' ' with
  | Some (department, _catalog) -> department
  | None -> class_code
;;

let letter_grade_order =
  [ "A+"; "A"; "A-"; "B+"; "B"; "B-"; "C+"; "C"; "C-"; "D+"; "D"; "D-"; "F" ]
;;

let letter_grade_bins offering =
  let counts_by_grade =
    offering.Offering.grade_counts
    |> List.fold ~init:String.Map.empty ~f:(fun acc (grade, count) ->
      Map.update acc grade ~f:(function
        | None -> count
        | Some existing -> existing + count))
  in
  List.map letter_grade_order ~f:(fun grade ->
    grade, Option.value (Map.find counts_by_grade grade) ~default:0)
;;

let chart_term_dropdown professor_entry ~current_term ~set_selected_term =
  Vdom.Node.select
    ~attrs:
      [ Vdom.Attr.class_ "chart-term-select"
      ; Vdom.Attr.on_change (fun _ value -> set_selected_term (Some value))
      ]
    (List.map professor_entry.Professor.terms ~f:(fun term ->
       Vdom.Node.option
         ~attrs:
           [ Vdom.Attr.value term.Offering.term_code
           ; Vdom.Attr.bool_property "selected" (String.equal term.term_code current_term)
           ]
         [ Vdom.Node.text term.term_label ]))
;;

let grade_distribution_chart offering =
  let bins = letter_grade_bins offering in
  let denominator = Int.max 1 offering.Offering.total_count in
  let percentages =
    List.map bins ~f:(fun (_grade, count) -> (Float.of_int count /. Float.of_int denominator) *. 100.)
  in
  let highest_pct = List.fold percentages ~init:0.0 ~f:Float.max in
  let axis_max = if Float.( <= ) highest_pct 0.0 then 1.0 else highest_pct in
  let y_ticks =
    List.init 7 ~f:(fun idx ->
      let remaining = 6 - idx in
      axis_max *. Float.of_int remaining /. 6.0)
  in
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "grade-chart" ]
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "grade-plot-grid" ]
        [ Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "grade-y-axis" ]
            (List.map y_ticks ~f:(fun value ->
               Vdom.Node.div
                 ~attrs:[ Vdom.Attr.class_ "grade-y-tick" ]
                 [ Vdom.Node.textf "%.1f%%" value ]))
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "grade-plot-main" ]
            [ Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "grade-bars-frame" ]
                (List.zip_exn bins percentages
                 |> List.map ~f:(fun ((_grade, count), pct) ->
                    let scaled_height_pct =
                      if Float.( <= ) highest_pct 0.0 then 0.0 else (pct /. highest_pct) *. 100.
                    in
                    Vdom.Node.div
                      ~attrs:
                        [ Vdom.Attr.class_ "grade-bar-cell"
                        ; Vdom.Attr.title (Printf.sprintf "%d students (%.1f%%)" count pct)
                        ]
                      [ Vdom.Node.div
                          ~attrs:
                            [ Vdom.Attr.class_ "grade-bar-fill"
                            ; Vdom.Attr.style
                                (Css_gen.create
                                   ~field:"height"
                                   ~value:(Printf.sprintf "%.1f%%" scaled_height_pct))
                            ]
                          []
                      ]))
            ; Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "grade-x-label-row" ]
                (List.map bins ~f:(fun (grade, _count) ->
                   Vdom.Node.div
                     ~attrs:[ Vdom.Attr.class_ "grade-x-label" ]
                     [ Vdom.Node.text grade ]))
            ]
        ]
    ]
;;

let make_rank_item ~rank ~on_click offering =
  Vdom.Node.li
    ~attrs:[ Vdom.Attr.class_ "rank-item"; Vdom.Attr.on_click (fun _ -> on_click) ]
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "rank-main" ]
        [ Vdom.Node.span ~attrs:[ Vdom.Attr.class_ "rank-num" ] [ Vdom.Node.textf "%d" rank ]
        ; Vdom.Node.div
            [ Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "rank-class" ]
                [ Vdom.Node.text offering.Offering.class_code ]
            ; Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "rank-meta" ]
                [ Vdom.Node.textf "%s | %s" offering.instructor_name offering.term_label ]
            ]
        ]
    ; Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "rank-metrics" ]
        [ Vdom.Node.span [ Vdom.Node.textf "Fail %s" (format_pct offering.fail_rate) ]
        ; Vdom.Node.span
            [ Vdom.Node.textf "Left skew %.1f" (offering.left_skew_score *. 100.) ]
        ; Vdom.Node.span [ Vdom.Node.textf "Avg GPA %s" (format_gpa offering.mean_gpa) ]
        ]
    ]
;;

let ranking_panel ~title ~on_pick offerings =
  Vdom.Node.section
    ~attrs:[ Vdom.Attr.class_ "panel" ]
    [ Vdom.Node.h2 ~attrs:[ Vdom.Attr.class_ "panel-title" ] [ Vdom.Node.text title ]
    ; Vdom.Node.ol
        ~attrs:[ Vdom.Attr.class_ "rank-list" ]
        (List.take offerings 12
         |> List.mapi ~f:(fun idx item -> make_rank_item ~rank:(idx + 1) ~on_click:(on_pick item) item))
    ]
;;

let class_button ~is_active ~label ~on_click =
  let classes = if is_active then "chip chip-active" else "chip" in
  Vdom.Node.button
    ~attrs:[ Vdom.Attr.class_ classes; Vdom.Attr.on_click (fun _ -> on_click) ]
    [ Vdom.Node.text label ]
;;

let app =
  let%sub active_page, set_active_page = Bonsai.state (module String) ~default_model:"lookup" in
  let%sub class_query, set_class_query = Bonsai.state (module String) ~default_model:"" in
  let%sub selected_department, set_selected_department = Bonsai.state_opt (module String) in
  let%sub selected_class, set_selected_class = Bonsai.state_opt (module String) in
  let%sub selected_professor, set_selected_professor = Bonsai.state_opt (module String) in
  let%sub selected_term, set_selected_term = Bonsai.state_opt (module String) in
  let%arr active_page
  and set_active_page
  and class_query
  and set_class_query
  and selected_department
  and set_selected_department
  and selected_class
  and set_selected_class
  and selected_professor
  and set_selected_professor
  and selected_term
  and set_selected_term in
  let normalized_query = String.strip class_query |> String.lowercase in
  let is_searching = not (String.is_empty normalized_query) in
  let classes = app_data.classes in
  let departments =
    classes
    |> List.map ~f:(fun entry -> department_of_class_code entry.Class_entry.class_code)
    |> List.dedup_and_sort ~compare:String.compare
  in
  let classes_in_department =
    match selected_department with
    | None -> []
    | Some department ->
      List.filter classes ~f:(fun entry ->
        String.equal (department_of_class_code entry.Class_entry.class_code) department)
  in
  let class_pool = if is_searching then classes else classes_in_department in
  let filtered_classes =
    if not is_searching
    then class_pool
    else
      class_pool
      |> List.filter ~f:(fun entry ->
           String.is_substring
             (String.lowercase entry.Class_entry.class_code)
             ~substring:normalized_query
           || String.is_substring (String.lowercase entry.title) ~substring:normalized_query)
  in
  let selected_class_entry =
    selected_class
      |> Option.bind ~f:(fun class_code ->
      List.find classes ~f:(fun entry -> String.equal entry.Class_entry.class_code class_code))
  in
  let selected_professor_entry =
    match selected_class_entry, selected_professor with
    | Some class_entry, Some professor_name ->
      List.find class_entry.professors ~f:(fun professor -> String.equal professor.name professor_name)
    | _ -> None
  in
  let selected_offering =
    match selected_professor_entry, selected_term with
    | Some professor_entry, Some term_code ->
      List.find professor_entry.terms ~f:(fun term -> String.equal term.term_code term_code)
    | _ -> None
  in
  let select_offering offering =
    Vdom.Effect.Many
      [ set_selected_department (Some (department_of_class_code offering.Offering.class_code))
      ; set_selected_class (Some offering.Offering.class_code)
      ; set_selected_professor (Some offering.Offering.instructor_name)
      ; set_selected_term (Some offering.Offering.term_code)
      ]
  in
  let query_input =
    Vdom.Node.input
      ~attrs:
        [ Vdom.Attr.class_ "search-input"
        ; Vdom.Attr.string_property "value" class_query
        ; Vdom.Attr.string_property "placeholder" "Search class code or title (e.g. MATH 31A)"
        ; Vdom.Attr.on_input (fun _ -> set_class_query)
        ]
      ()
  in
  let class_buttons =
    if (not is_searching) && Option.is_none selected_department
    then
      [ Vdom.Node.p
          ~attrs:[ Vdom.Attr.class_ "empty-state" ]
          [ Vdom.Node.text "Choose a department first." ]
      ]
    else if List.is_empty filtered_classes
    then [ Vdom.Node.p ~attrs:[ Vdom.Attr.class_ "empty-state" ] [ Vdom.Node.text "No classes found." ] ]
    else
      filtered_classes
      |> List.map ~f:(fun entry ->
        let default_professor, default_term =
          match entry.Class_entry.professors with
          | [] -> None, None
          | professor :: _ ->
            ( Some professor.Professor.name
            , List.hd professor.Professor.terms
              |> Option.map ~f:(fun offering -> offering.Offering.term_code) )
        in
        class_button
          ~is_active:
            (Option.value_map selected_class ~default:false ~f:(String.equal entry.Class_entry.class_code))
          ~label:(Printf.sprintf "%s - %s" entry.Class_entry.class_code entry.Class_entry.title)
          ~on_click:
            (Vdom.Effect.Many
               [ set_selected_department
                   (Some (department_of_class_code entry.Class_entry.class_code))
               ; set_selected_class (Some entry.Class_entry.class_code)
                ; set_selected_professor default_professor
                ; set_selected_term default_term
                ]))
  in
  let department_buttons =
    if List.is_empty departments
    then [ Vdom.Node.p ~attrs:[ Vdom.Attr.class_ "empty-state" ] [ Vdom.Node.text "No departments found." ] ]
    else
      departments
      |> List.map ~f:(fun department ->
        class_button
          ~is_active:
            (Option.value_map selected_department ~default:false ~f:(String.equal department))
          ~label:department
          ~on_click:
            (Vdom.Effect.Many
               [ set_selected_department (Some department)
               ; set_selected_class None
               ; set_selected_professor None
               ; set_selected_term None
               ]))
  in
  let professor_buttons =
    match selected_class_entry with
    | None -> [ Vdom.Node.p ~attrs:[ Vdom.Attr.class_ "empty-state" ] [ Vdom.Node.text "Choose a class first." ] ]
    | Some class_entry ->
      class_entry.professors
      |> List.map ~f:(fun professor ->
        let default_term =
          List.hd professor.Professor.terms
          |> Option.map ~f:(fun offering -> offering.Offering.term_code)
        in
        class_button
          ~is_active:
            (Option.value_map selected_professor ~default:false ~f:(String.equal professor.Professor.name))
          ~label:professor.Professor.name
          ~on_click:
            (Vdom.Effect.Many
               [ set_selected_professor (Some professor.Professor.name)
               ; set_selected_term default_term
               ]))
  in
  let term_buttons =
    match selected_professor_entry with
    | None ->
      [ Vdom.Node.p
          ~attrs:[ Vdom.Attr.class_ "empty-state" ]
          [ Vdom.Node.text "Choose a professor to see terms." ]
      ]
    | Some professor_entry ->
      professor_entry.terms
      |> List.map ~f:(fun offering ->
        class_button
          ~is_active:(Option.value_map selected_term ~default:false ~f:(String.equal offering.term_code))
          ~label:offering.term_label
          ~on_click:(set_selected_term (Some offering.term_code)))
  in
  let details_panel =
    match selected_offering with
    | None ->
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "panel" ]
        [ Vdom.Node.h2 [ Vdom.Node.text "Class Details" ]
        ; Vdom.Node.p
            ~attrs:[ Vdom.Attr.class_ "empty-state" ]
            [ Vdom.Node.text "Pick class, professor, and term to inspect grade distribution." ]
        ]
    | Some offering ->
      let term_dropdown =
        match selected_professor_entry with
        | None -> Vdom.Node.none
        | Some professor_entry ->
          chart_term_dropdown
            professor_entry
            ~current_term:offering.Offering.term_code
            ~set_selected_term
      in
      Vdom.Node.section
        ~attrs:[ Vdom.Attr.class_ "panel" ]
        [ Vdom.Node.h2 [ Vdom.Node.text "Class Details" ]
        ; Vdom.Node.h3
            ~attrs:[ Vdom.Attr.class_ "detail-title" ]
            [ Vdom.Node.textf "%s - %s" offering.class_code offering.course_title ]
        ; Vdom.Node.p
            ~attrs:[ Vdom.Attr.class_ "detail-subtitle" ]
            [ Vdom.Node.textf "%s | %s" offering.instructor_name offering.term_label ]
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "metric-grid" ]
            [ Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "metric-card" ]
                [ Vdom.Node.p [ Vdom.Node.text "Fail rate" ]
                ; Vdom.Node.strong [ Vdom.Node.text (format_pct offering.fail_rate) ]
                ]
            ; Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "metric-card" ]
                [ Vdom.Node.p [ Vdom.Node.text "Left skew" ]
                ; Vdom.Node.strong
                    [ Vdom.Node.textf "%.1f" (offering.left_skew_score *. 100.) ]
                ]
            ; Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "metric-card" ]
                [ Vdom.Node.p [ Vdom.Node.text "Average GPA" ]
                ; Vdom.Node.strong [ Vdom.Node.text (format_gpa offering.mean_gpa) ]
                ]
            ; Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "metric-card" ]
                [ Vdom.Node.p [ Vdom.Node.text "Students counted" ]
                ; Vdom.Node.strong [ Vdom.Node.textf "%d" offering.total_count ]
                ]
            ]
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "curve-title" ]
            [ Vdom.Node.text "Grade Distribution Curve" ]
        ; Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "chart-controls" ] [ term_dropdown ]
        ; grade_distribution_chart offering
        ]
  in
  let lookup_panel =
    let class_step_label = if is_searching then "1) Select class" else "2) Select class" in
    let professor_step_label = if is_searching then "2) Select professor" else "3) Select professor" in
    let term_step_label = if is_searching then "3) Select term" else "4) Select term" in
    let department_block =
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "selector-block" ]
        [ Vdom.Node.h3 [ Vdom.Node.text "1) Select department" ]
        ; Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "chip-wrap" ] department_buttons
        ]
    in
    let class_block =
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "selector-block" ]
        [ Vdom.Node.h3 [ Vdom.Node.text class_step_label ]
        ; Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "chip-wrap" ] class_buttons
        ]
    in
    let professor_block =
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "selector-block" ]
        [ Vdom.Node.h3 [ Vdom.Node.text professor_step_label ]
        ; Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "chip-wrap" ] professor_buttons
        ]
    in
    let term_block =
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "selector-block" ]
        [ Vdom.Node.h3 [ Vdom.Node.text term_step_label ]
        ; Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "chip-wrap" ] term_buttons
        ]
    in
    let lookup_children =
      [ Vdom.Node.h2 [ Vdom.Node.text "Lookup Any Class" ]; query_input ]
      @ (if is_searching then [] else [ department_block ])
      @ [ class_block; professor_block; term_block ]
    in
    Vdom.Node.section
      ~attrs:[ Vdom.Attr.class_ "panel lookup-panel" ]
      lookup_children
  in
  let hardest_panel =
    Vdom.Node.div
      [ Vdom.Node.section
          ~attrs:[ Vdom.Attr.class_ "panel special-header" ]
          [ Vdom.Node.h2 [ Vdom.Node.text "Hardest Classes" ]
          ; Vdom.Node.p [ Vdom.Node.text "Special page for fail rate, left skew, and lowest GPA rankings." ]
          ]
      ; Vdom.Node.section
          ~attrs:[ Vdom.Attr.class_ "top-grid" ]
          [ ranking_panel ~title:"Highest Fail Rate" ~on_pick:select_offering app_data.top_fail
          ; ranking_panel ~title:"Most Left-Skewed" ~on_pick:select_offering app_data.top_left_skew
          ; ranking_panel ~title:"Lowest Average GPA" ~on_pick:select_offering app_data.top_low_gpa
          ]
      ; details_panel
      ]
  in
  let page_tab ~key ~label =
    Vdom.Node.button
      ~attrs:
        [ Vdom.Attr.class_
            (if String.equal active_page key
             then "page-tab page-tab-active"
             else "page-tab")
        ; Vdom.Attr.on_click (fun _ -> set_active_page key)
        ]
      [ Vdom.Node.text label ]
  in
  let page_content =
    if String.equal active_page "hardest"
    then hardest_panel
    else Vdom.Node.div [ lookup_panel; details_panel ]
  in
  Vdom.Node.main
    ~attrs:[ Vdom.Attr.class_ "app-shell" ]
    [ Vdom.Node.section
        ~attrs:[ Vdom.Attr.class_ "hero" ]
        [ Vdom.Node.h1 [ Vdom.Node.text "UCLA Class Outcomes Explorer" ]
        ; Vdom.Node.p
            ~attrs:[ Vdom.Attr.class_ "hero-meta" ]
            [ Vdom.Node.textf "%d classes indexed" (List.length app_data.classes) ]
        ]
    ; Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "page-tabs" ]
        [ page_tab ~key:"lookup" ~label:"Lookup Any Class"
        ; page_tab ~key:"hardest" ~label:"Hardest Classes"
        ]
    ; page_content
    ]
;;

let () = Bonsai_web.Start.start ~bind_to_element_with_id:"app" app
