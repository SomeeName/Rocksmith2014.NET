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
        internal const int StandardLength = 6;

        /// <summary>
        /// The highest number of strings an arrangement can have.
        /// </summary>
        public const int MaxLength = 8;

        private const int MinExtendedStrings = 5;

        // Charter writes extendedRange="0" for standard arrangements
        private const string StandardRange = "0";
        private const string ExtendedRangeVersion = "1";

        /// <summary>
        /// The tuning of each string, represented as an offset from standard tuning. Starts with the lowest string.
        /// Always has at least six values, also for bass. Use ExtendedStringCount for the number of strings.
        /// </summary>
        public short[] Strings { get; private set; } = new short[StandardLength];

        /// <summary>
        /// The number of strings in an extended range arrangement, or zero for standard arrangements.
        /// </summary>
        public int ExtendedStringCount { get; private set; }

        public bool IsExtendedRange => ExtendedStringCount != 0;

        /// <summary>
        /// Makes this an extended range tuning with 5 to 8 strings. Keeps the current tuning offsets.
        /// </summary>
        public void SetExtendedStringCount(int count)
        {
            if (!IsValidExtendedStringCount(count))
                throw new ArgumentOutOfRangeException(nameof(count), count, "The string count must be from 5 to 8.");

            var strings = new short[Math.Max(StandardLength, count)];
            Array.Copy(Strings, strings, Math.Min(Strings.Length, strings.Length));

            Strings = strings;
            ExtendedStringCount = count;
        }

        // TODO: Remove when extended range arrangements can be built
        /// <summary>
        /// Throws a NotSupportedException if this is an extended range tuning.
        /// </summary>
        public void ThrowIfExtendedRange()
        {
            if (IsExtendedRange)
                throw new NotSupportedException("Extended range arrangements are not supported yet.");
        }

        private static bool IsValidExtendedStringCount(int count) =>
            count >= MinExtendedStrings && count <= MaxLength;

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
            else
                RejectUnmarkedExtendedRange(reader);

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

        // Charter versions before 0.23.6 wrote 7 and 8 string charts without the extendedRange attribute.
        // Reading them as six string charts would lose the extra strings.
        private static void RejectUnmarkedExtendedRange(XmlReader reader)
        {
            if (int.TryParse(reader.GetAttribute("strings"), NumberStyles.None, NumberFormatInfo.InvariantInfo, out int count) && count > StandardLength)
                throw new InvalidDataException($"The arrangement has {count} strings, but it is not marked as extended range. Export it again with a newer version of the editor.");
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
