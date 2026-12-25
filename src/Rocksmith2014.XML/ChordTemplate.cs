using System;
using System.Globalization;
using System.Xml;
using System.Xml.Schema;
using System.Xml.Serialization;

namespace Rocksmith2014.XML
{
    /// <summary>
    /// Represents a chord template.
    /// </summary>
    public sealed class ChordTemplate : IXmlSerializable
    {
        /// <summary>
        /// Gets or sets the name of the chord.
        /// </summary>
        public string Name { get; set; } = string.Empty;

        /// <summary>
        /// Gets or sets the "display name" of the chord.
        /// <para>
        /// May contain suffixes "-arp" for arpeggios and "-nop" for double stop panels.
        /// </para>
        /// </summary>
        public string DisplayName
        {
            get => displayName;
            set { displayName = value; IsArpeggio = value.EndsWith("-arp", StringComparison.Ordinal); }
        }

        /// <summary>
        /// Returns true if the display name has a "-arp" suffix.
        /// </summary>
        public bool IsArpeggio { get; private set; }

        /// <summary>
        /// The fingering of the chord template.
        /// </summary>
        public readonly sbyte[] Fingers = { -1, -1, -1, -1, -1, -1 };

        /// <summary>
        /// The frets of the chord template.
        /// </summary>
        public readonly sbyte[] Frets = { -1, -1, -1, -1, -1, -1 };

        private string displayName = string.Empty;

        /// <summary>
        /// Creates a new chord template.
        /// </summary>
        public ChordTemplate() { }

        /// <summary>
        /// Creates a new chord template with the given properties.
        /// </summary>
        /// <param name="chordName">The name of the chord.</param>
        /// <param name="displayName">The display name of the chord.</param>
        /// <param name="fingers">The fingering of the chord.</param>
        /// <param name="frets">The frets of the chord.</param>
        public ChordTemplate(string chordName, string displayName, sbyte[] fingers, sbyte[] frets)
        {
            Name = chordName;
            DisplayName = displayName;
            Array.Copy(frets, Frets, 6);
            Array.Copy(fingers, Fingers, 6);
        }

        /// <summary>
        /// Sets the fingering of the chord template.
        /// </summary>
        /// <param name="lowE">The low E string in standard tuning.</param>
        /// <param name="A">The A string in standard tuning.</param>
        /// <param name="D">The D string in standard tuning.</param>
        /// <param name="G">The G string in standard tuning.</param>
        /// <param name="B">The B string in standard tuning.</param>
        /// <param name="highE">The high E string in standard tuning.</param>
        public void SetFingering(sbyte lowE, sbyte A, sbyte D, sbyte G, sbyte B, sbyte highE)
        {
            Fingers[0] = lowE;
            Fingers[1] = A;
            Fingers[2] = D;
            Fingers[3] = G;
            Fingers[4] = B;
            Fingers[5] = highE;
        }

        /// <summary>
        /// Sets the frets of the chord template.
        /// </summary>
        /// <param name="lowE">The low E string in standard tuning.</param>
        /// <param name="A">The A string in standard tuning.</param>
        /// <param name="D">The D string in standard tuning.</param>
        /// <param name="G">The G string in standard tuning.</param>
        /// <param name="B">The B string in standard tuning.</param>
        /// <param name="highE">The high E string in standard tuning.</param>
        public void SetFrets(sbyte lowE, sbyte A, sbyte D, sbyte G, sbyte B, sbyte highE)
        {
            Frets[0] = lowE;
            Frets[1] = A;
            Frets[2] = D;
            Frets[3] = G;
            Frets[4] = B;
            Frets[5] = highE;
        }

        public override string ToString()
        {
            string result = $"Name: \"{Name}\", Display Name: \"{DisplayName}\", ";

            for (int i = 0; i < 6; i++)
            {
                if (Frets[i] != -1)
                    result += $"Fret{i}={Frets[i]} ";

                if (Fingers[i] != -1)
                    result += $"Finger{i}={Fingers[i]} ";
            }

            return result;
        }

        #region IXmlSerializable Implementation

        XmlSchema? IXmlSerializable.GetSchema() => null;

        void IXmlSerializable.ReadXml(XmlReader reader)
        {
            Name = reader.GetAttribute("chordName") ?? Name;
            DisplayName = reader.GetAttribute("displayName") ?? DisplayName;

            ReadStrings(reader, "finger", Fingers);
            ReadStrings(reader, "fret", Frets);

            reader.ReadStartElement();
        }

        void IXmlSerializable.WriteXml(XmlWriter writer)
        {
            writer.WriteAttributeString("chordName", Name);
            writer.WriteAttributeString("displayName", DisplayName);

            WriteStrings(writer, "finger", Fingers);
            WriteStrings(writer, "fret", Frets);
        }

        private static void ReadStrings(XmlReader reader, string attributePrefix, sbyte[] values)
        {
            for (int i = 0; i < values.Length; i++)
            {
                string? value = reader.GetAttribute($"{attributePrefix}{i}");
                if (value is not null)
                    values[i] = sbyte.Parse(value, NumberFormatInfo.InvariantInfo);
            }
        }

        private static void WriteStrings(XmlWriter writer, string attributePrefix, sbyte[] values)
        {
            for (int i = 0; i < values.Length; i++)
            {
                if (values[i] != -1 || !InstrumentalArrangement.UseAbridgedXml)
                    writer.WriteAttributeString($"{attributePrefix}{i}", values[i].ToString(NumberFormatInfo.InvariantInfo));
            }
        }

        #endregion
    }
}
