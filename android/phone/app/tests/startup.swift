// On macOS, inspect every frame of an OrgPhone cold-start recording.
// Include the transition from the emulator launcher, but exclude system bars.
import AVFoundation
import Foundation

guard CommandLine.arguments.count == 3, ["dark", "light"].contains(CommandLine.arguments[1])
else { fatalError("Expected dark|light and a screenrecord MP4") }
let dark = CommandLine.arguments[1] == "dark"
let asset = AVURLAsset(url: URL(fileURLWithPath: CommandLine.arguments[2]))
let reader = try AVAssetReader(asset: asset)
let output = AVAssetReaderTrackOutput(
    track: asset.tracks(withMediaType: .video)[0],
    outputSettings: [kCVPixelBufferPixelFormatTypeKey as String: kCVPixelFormatType_32BGRA])
reader.add(output)
guard reader.startReading() else { fatalError("Cannot decode startup recording") }

func brightness(_ frame: CVPixelBuffer) -> Int {
    CVPixelBufferLockBaseAddress(frame, .readOnly)
    defer { CVPixelBufferUnlockBaseAddress(frame, .readOnly) }
    let width = CVPixelBufferGetWidth(frame), height = CVPixelBufferGetHeight(frame)
    let pixels = CVPixelBufferGetBaseAddress(frame)!.assumingMemoryBound(to: UInt8.self)
    let row = CVPixelBufferGetBytesPerRow(frame)
    var samples = [Int]()
    for y in stride(from: height / 10, to: 9 * height / 10, by: 14) {
        for x in stride(from: 0, to: width, by: 12) {
            let p = pixels + row * y + 4 * x
            samples.append((Int(p[0]) + 6 * Int(p[1]) + 3 * Int(p[2])) / 10)
        }
    }
    samples.sort()
    return samples[samples.count / 2]
}

var frames = 0, peak = 0, last = 0
var failures = [Double]()
while let sample = output.copyNextSampleBuffer(), let frame = CMSampleBufferGetImageBuffer(sample) {
    let time = CMSampleBufferGetPresentationTimeStamp(sample).seconds
    last = brightness(frame)
    peak = max(peak, last)
    // Light mode starts on the emulator's dark wallpaper. Only check for
    // regressions once the light launch surface is visible.
    if dark ? last > 128 : (peak > 200 && last < 128) { failures.append(time) }
    frames += 1
}
guard reader.status == .completed && frames > 5 else { fatalError("Incomplete recording") }
print("Frames: \(frames), peak median: \(peak), final median: \(last)")
if !failures.isEmpty || (dark ? last > 65 : last < 200) {
    print("Unexpected brightness at seconds: \(failures)")
    exit(1)
}
