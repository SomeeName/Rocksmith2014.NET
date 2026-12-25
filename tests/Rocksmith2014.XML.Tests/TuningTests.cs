using FluentAssertions;

using System;
using System.IO;

using Xunit;

namespace Rocksmith2014.XML.Tests
{
    public static class TuningTests
    {
        private const string EStandard =
            "string0=\"0\" string1=\"0\" string2=\"0\" string3=\"0\" string4=\"0\" string5=\"0\"";

        private const string DropD =
            "string0=\"-2\" string1=\"0\" string2=\"0\" string3=\"0\" string4=\"0\" string5=\"0\"";

        // Returns the test arrangement with the given tuning.
        private static string CreateXml(string tuningAttributes, bool isBass = false)
        {
            string xml = File.ReadAllText("instrumental.xml")
                .Replace($"<tuning {EStandard} />", $"<tuning {tuningAttributes} />");

            return isBass
                ? xml.Replace("pathLead=\"1\"", "pathLead=\"0\"").Replace("pathBass=\"0\"", "pathBass=\"1\"")
                : xml;
        }

        private static T WithTempFile<T>(Func<string, T> func)
        {
            string path = Path.GetTempFileName();
            try
            {
                return func(path);
            }
            finally
            {
                File.Delete(path);
            }
        }

        private static InstrumentalArrangement Load(string xml) =>
            WithTempFile(path =>
            {
                File.WriteAllText(path, xml);
                return InstrumentalArrangement.Load(path);
            });

        private static MetaData ReadMetaData(string xml) =>
            WithTempFile(path =>
            {
                File.WriteAllText(path, xml);
                return MetaData.Read(path);
            });

        private static string Save(InstrumentalArrangement arrangement) =>
            WithTempFile(path =>
            {
                arrangement.Save(path);
                return File.ReadAllText(path);
            });

        [Theory]
        [InlineData(DropD)]
        // Charter 0.25.1, six string guitar and four string bass
        [InlineData("extendedRange=\"0\" " + DropD + " strings=\"6\"")]
        [InlineData("extendedRange=\"0\" " + DropD + " strings=\"4\"")]
        [InlineData(DropD + " string6=\"0\" strings=\"6\"")]
        public static void StandardTuningIsReadAndWrittenWithSixStrings(string attributes)
        {
            var arrangement = Load(CreateXml(attributes));

            arrangement.MetaData.Tuning.IsExtendedRange.Should().BeFalse();
            arrangement.MetaData.Tuning.Strings.Should().Equal(-2, 0, 0, 0, 0, 0);
            Save(arrangement).Should().Contain($"<tuning {DropD} />");
        }

        [Theory]
        [InlineData(5, true)]
        [InlineData(6, true)]
        [InlineData(7, false)]
        [InlineData(8, false)]
        public static void ExtendedRangeTuningRoundTrip(int count, bool isBass)
        {
            var arrangement = new InstrumentalArrangement();
            arrangement.MetaData.ArrangementProperties.PathBass = isBass;
            arrangement.MetaData.Tuning.SetExtendedStringCount(count);
            arrangement.MetaData.Tuning.Strings[0] = -2;
            arrangement.MetaData.Tuning.Strings[count - 1] = 1;

            string xml = Save(arrangement);
            var tuning = Load(xml).MetaData.Tuning;

            xml.Should().Contain($"<tuning extendedRange=\"1\" strings=\"{count}\" string0=\"-2\"");
            tuning.ExtendedStringCount.Should().Be(count);
            tuning.Strings.Should().Equal(arrangement.MetaData.Tuning.Strings);
            ReadMetaData(xml).Tuning.Should().BeEquivalentTo(tuning);
        }

        [Fact]
        public static void CanReadExtendedRangeTuningWrittenByCharter()
        {
            // Charter 0.25.1, seven string guitar in drop A
            var tuning = ReadMetaData(CreateXml($"extendedRange=\"1\" {DropD} string6=\"0\" strings=\"7\"")).Tuning;

            tuning.ExtendedStringCount.Should().Be(7);
            tuning.Strings.Should().Equal(-2, 0, 0, 0, 0, 0, 0);
        }

        [Theory]
        [InlineData("extendedRange=\"2\" strings=\"7\" string6=\"0\"", false)] // Unknown version
        [InlineData("extendedRange=\"1\" string6=\"0\"", false)] // No string count
        [InlineData("extendedRange=\"1\" strings=\"x\"", false)]
        [InlineData("extendedRange=\"1\" strings=\"9\" string6=\"0\" string7=\"0\" string8=\"0\"", false)]
        [InlineData("extendedRange=\"1\" strings=\"8\" string6=\"0\"", false)] // No tuning for the last string
        [InlineData("extendedRange=\"1\" strings=\"6\"", false)] // Not an extended range guitar
        [InlineData("extendedRange=\"1\" strings=\"7\" string6=\"0\"", true)] // Too many strings for a bass
        public static void InvalidExtendedRangeTuningIsRejected(string attributes, bool isBass)
        {
            string xml = CreateXml($"{attributes} {DropD}", isBass);

            FluentActions.Invoking(() => Load(xml)).Should().Throw<InvalidDataException>();
            FluentActions.Invoking(() => ReadMetaData(xml)).Should().Throw<InvalidDataException>();
        }

        [Theory]
        [InlineData("string6=\"0\" strings=\"7\"")]
        [InlineData("string6=\"0\" string7=\"0\" strings=\"8\"")]
        [InlineData("extendedRange=\"0\" string6=\"0\" strings=\"7\"")]
        public static void ExtendedRangeTuningWithoutMarkerIsRejected(string attributes)
        {
            string xml = CreateXml($"{DropD} {attributes}");

            FluentActions.Invoking(() => Load(xml)).Should().Throw<InvalidDataException>().WithMessage("*not marked as extended range*");
            FluentActions.Invoking(() => ReadMetaData(xml)).Should().Throw<InvalidDataException>();
        }

        [Theory]
        [InlineData(4)]
        [InlineData(9)]
        public static void StringCountOutsideExtendedRangeIsRejected(int count)
        {
            FluentActions.Invoking(() => new Tuning().SetExtendedStringCount(count))
                .Should().Throw<ArgumentOutOfRangeException>();
        }

        [Fact]
        public static void SettingExtendedStringCountPreservesTuning()
        {
            var tuning = new Tuning();
            tuning.SetTuning(1, 2, 3, 4, 5, 6);

            tuning.SetExtendedStringCount(8);

            tuning.Strings.Should().Equal(1, 2, 3, 4, 5, 6, 0, 0);
        }
    }
}
