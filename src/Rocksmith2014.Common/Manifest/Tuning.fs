// fsharplint:disable RecordFieldNames
namespace Rocksmith2014.Common.Manifest

type Tuning =
    { string0: int16
      string1: int16
      string2: int16
      string3: int16
      string4: int16
      /// None for a five string bass.
      string5: int16 option
      /// Seven and eight string guitar only.
      string6: int16 option
      /// Eight string guitar only.
      string7: int16 option }

    member this.ToArray() =
        [| Some this.string0
           Some this.string1
           Some this.string2
           Some this.string3
           Some this.string4
           this.string5
           this.string6
           this.string7 |]
        |> Array.choose id

    static member Default =
        Tuning.FromArray(Array.zeroCreate 6)

    /// Creates a tuning from the values of five to eight strings.
    static member FromArray(strings: int16 array) =
        { string0 = strings[0]
          string1 = strings[1]
          string2 = strings[2]
          string3 = strings[3]
          string4 = strings[4]
          string5 = Array.tryItem 5 strings
          string6 = Array.tryItem 6 strings
          string7 = Array.tryItem 7 strings }
