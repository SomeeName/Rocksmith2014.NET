using FluentAssertions;

using System;
using System.IO;

using Xunit;

namespace Rocksmith2014.XML.Tests
{
    public static class ChordTemplateTests
    {
        private static ChordTemplate CreateTemplate(int length, int usedString)
        {
            var fingers = new sbyte[length];
            var frets = new sbyte[length];
            Array.Fill(fingers, (sbyte)-1);
            Array.Fill(frets, (sbyte)-1);
            fingers[usedString] = 2;
            frets[usedString] = 5;

            return new ChordTemplate("A", "A", fingers, frets);
        }

        private static InstrumentalArrangement CreateArrangement(int extendedStringCount, bool isBass, ChordTemplate template)
        {
            var arrangement = new InstrumentalArrangement();
            arrangement.MetaData.ArrangementProperties.PathBass = isBass;
            if (extendedStringCount != 0)
                arrangement.MetaData.Tuning.SetExtendedStringCount(extendedStringCount);
            arrangement.ChordTemplates.Add(template);
            return arrangement;
        }

        // Saves the arrangement, edits the text and loads it again.
        private static InstrumentalArrangement SaveAndLoad(
            InstrumentalArrangement arrangement, bool abridged = true, Func<string, string> edit = null)
        {
            string path = Path.GetTempFileName();
            try
            {
                arrangement.Save(path, abridged);
                if (edit is not null)
                    File.WriteAllText(path, edit(File.ReadAllText(path)));

                return InstrumentalArrangement.Load(path);
            }
            finally
            {
                File.Delete(path);
            }
        }

        [Theory]
        [InlineData(0, false, 6)]
        [InlineData(5, true, 6)]
        [InlineData(6, true, 6)]
        [InlineData(7, false, 7)]
        [InlineData(8, false, 8)]
        public static void LastStringRoundTrip(int extendedStringCount, bool isBass, int expectedLength)
        {
            int lastString = (extendedStringCount == 0 ? 6 : extendedStringCount) - 1;
            var template = CreateTemplate(lastString + 1, lastString);
            var arrangement = CreateArrangement(extendedStringCount, isBass, template);

            foreach (bool abridged in new[] { true, false })
            {
                var loaded = SaveAndLoad(arrangement, abridged).ChordTemplates[0];

                loaded.Frets.Should().HaveCount(expectedLength).And.Equal(template.Frets);
                loaded.Fingers.Should().HaveCount(expectedLength).And.Equal(template.Fingers);
            }
        }

        [Fact]
        public static void ExtraStringsOfStandardArrangementAreIgnored()
        {
            var arrangement = CreateArrangement(0, false, CreateTemplate(6, 5));

            var loaded = SaveAndLoad(arrangement, edit: xml => xml.Replace("fret5=", "fret6=\"3\" finger6=\"1\" fret5="));

            loaded.ChordTemplates[0].Frets.Should().Equal(-1, -1, -1, -1, -1, 5);
            loaded.ChordTemplates[0].Fingers.Should().Equal(-1, -1, -1, -1, -1, 2);
        }

        [Theory]
        [InlineData(5, true, 5)]
        [InlineData(7, false, 7)]
        public static void LoadingChordOnMissingStringIsRejected(int stringCount, bool isBass, int missingString)
        {
            var arrangement = CreateArrangement(stringCount, isBass, CreateTemplate(6, 0));

            FluentActions.Invoking(() => SaveAndLoad(arrangement, edit: xml => xml.Replace("fret0=", $"fret{missingString}=")))
                .Should().Throw<InvalidDataException>();
        }

        [Fact]
        public static void SavingChordOnMissingStringDoesNotTouchTheFile()
        {
            string path = Path.GetTempFileName();
            try
            {
                File.WriteAllText(path, "original");
                var arrangement = CreateArrangement(0, false, CreateTemplate(7, 6));

                FluentActions.Invoking(() => arrangement.Save(path)).Should().Throw<InvalidDataException>();
                File.ReadAllText(path).Should().Be("original");
            }
            finally
            {
                File.Delete(path);
            }
        }
    }
}
