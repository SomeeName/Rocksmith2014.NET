using System;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Xml;
using System.Xml.Schema;
using System.Xml.Serialization;

namespace Rocksmith2014.XML
{
    /// <summary>
    /// Represents the tuning of an instrumental arrangement.
    /// </summary>
    public sealed class Tuning : IXmlSerializable
    {
        private const int StandardLength = 6;
        private const int MinExtendedStrings = 5;
        private const int MaxExtendedStrings = 8;

        // Values of the extendedRange attribute. Charter writes 0 for standard arrangements.
        private const string StandardRange = "0";
        private const string ExtendedRangeVersion = "1";

        /// <summary>
        /// The tuning of each string, represented as an offset from standard tuning.
        /// <para>
        /// Contains at least six values. Index 0 is the lowest string of the instrument.
        /// </para>
        /// </summary>
        public short[] Strings { get; private set; } = new short[StandardLength];

        /// <summary>
        /// The number of strings in an extended range arrangement (7 or 8 string guitar, 5 or 6 string bass).
        /// Zero for standard arrangements.
        /// </summary>
        public int ExtendedStringCount { get; private set; }

        /// <summary>
        /// Returns true if the tuning is for an extended range arrangement.
        /// </summary>
        public bool IsExtendedRange => ExtendedStringCount != 0;

        /// <summary>
        /// Makes this a tuning for an extended range arrangement. The tuning offsets are preserved.
        /// </summary>
        /// <param name="count">The number of strings, from 5 to 8.</param>
        public void SetExtendedStringCount(int count)
        {
            if (!IsValidExtendedStringCount(count))
                throw new ArgumentOutOfRangeException(nameof(count), count, "The string count must be from 5 to 8.");

            var strings = new short[Math.Max(StandardLength, count)];
            Array.Copy(Strings, strings, Math.Min(Strings.Length, strings.Length));

            Strings = strings;
            ExtendedStringCount = count;
        }

        /// <summary>
        /// Throws an exception if the tuning is for an extended range arrangement.
        /// Called by code that can only handle six strings.
        /// </summary>
        public void ThrowIfExtendedRange()
        {
            if (IsExtendedRange)
                throw new NotSupportedException("Extended range arrangements are not supported yet.");
        }

        private static bool IsValidExtendedStringCount(int count) =>
            count >= MinExtendedStrings && count <= MaxExtendedStrings;

        /// <summary>
        /// Sets the tuning offset of the strings.
        /// </summary>
        /// <param name="lowE">The low E string in standard tuning.</param>
        /// <param name="A">The A string in standard tuning.</param>
        /// <param name="D">The D string in standard tuning.</param>
        /// <param name="G">The G string in standard tuning.</param>
        /// <param name="B">The B string in standard tuning.</param>
        /// <param name="highE">The high E string in standard tuning.</param>
        public void SetTuning(short lowE, short A, short D, short G, short B, short highE)
        {
            Strings[0] = lowE;
            Strings[1] = A;
            Strings[2] = D;
            Strings[3] = G;
            Strings[4] = B;
            Strings[5] = highE;
        }

        public override string ToString()
            => string.Join(", ", Strings.Select((offset, i) => $"String{i}: {offset}"));

        #region IXmlSerializable Implementation

        XmlSchema? IXmlSerializable.GetSchema() => null;

        void IXmlSerializable.ReadXml(XmlReader reader)
        {
            string? version = reader.GetAttribute("extendedRange");
            if (version is not (null or StandardRange))
                SetExtendedStringCount(ReadExtendedStringCount(reader, version));

            for (int i = 0; i < Strings.Length; i++)
            {
                string value = reader.GetAttribute($"string{i}")
                    ?? throw new InvalidDataException($"The tuning is missing the attribute string{i}.");
                Strings[i] = short.Parse(value, NumberFormatInfo.InvariantInfo);
            }

            reader.ReadStartElement();
        }

        void IXmlSerializable.WriteXml(XmlWriter writer)
        {
            if (IsExtendedRange)
            {
                writer.WriteAttributeString("extendedRange", ExtendedRangeVersion);
                writer.WriteAttributeString("strings", ExtendedStringCount.ToString(NumberFormatInfo.InvariantInfo));
            }

            for (int i = 0; i < Strings.Length; i++)
            {
                writer.WriteAttributeString($"string{i}", Strings[i].ToString(NumberFormatInfo.InvariantInfo));
            }
        }

        private static int ReadExtendedStringCount(XmlReader reader, string version)
        {
            if (version != ExtendedRangeVersion)
                throw new InvalidDataException($"Unsupported extended range version: \"{version}\".");

            string? strings = reader.GetAttribute("strings");
            if (!int.TryParse(strings, NumberStyles.None, NumberFormatInfo.InvariantInfo, out int count) || !IsValidExtendedStringCount(count))
                throw new InvalidDataException($"Invalid string count in an extended range tuning: \"{strings}\".");

            return count;
        }

        #endregion
    }
}
